(ns re-frame.vertica.causal
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [re-frame.vertica.react :as react]
            [re-frame.vertica.tracker :as tracker]
            [reagent.impl.component :as reagent-component]))

(def ^:private sentinel ::perturbed)
(def ^:private tracker-wildcard :re-frame.vertica/all)

(defn- reference-value? [value]
  (or (coll? value) (array? value)))

(defn- children [value]
  (cond
    (map? value) (map (fn [[key child]] [key child]) value)
    (vector? value) (map-indexed vector value)
    (array? value) (map-indexed vector (array-seq value))
    (set? value) (map (fn [item] [item item]) value)
    (sequential? value) (map-indexed vector value)
    :else []))

(defn- index-aligned! [replacements baseline counterfactual]
  (let [seen (js/WeakSet.)]
    (loop [stack [[baseline counterfactual]]]
      (when-let [[before after] (peek stack)]
        (let [stack (pop stack)]
          (if (or (not (reference-value? before))
                  ;; Identical subtrees need no replacement, nor do their children.
                  (identical? before after)
                  (.has seen before))
            (recur stack)
            (let [after-by-key (into {} (children after))]
              (.add seen before)
              (.set replacements before after)
              (recur
                (reduce (fn [result [key child]]
                          (if (contains? after-by-key key)
                            (conj result [child (get after-by-key key)])
                            result))
                        stack (children before))))))))))

(defn- replacement-index [prop-sources replay]
  (reduce
    (fn [index {:keys [query reaction]}]
      (if (contains? (:values replay) query)
        (do
          (index-aligned! index
                          (try @reaction (catch :default _ nil))
                          (get (:values replay) query))
          index)
        index))
    (js/WeakMap.) prop-sources))

(declare replace-references)

(defn- replace-map-references [value replacements seen]
  ;; Only rebuild entries that changed so unchanged subtrees keep identity.
  (reduce-kv (fn [result key child]
               (let [next-child (replace-references child replacements seen)]
                 (if (identical? child next-child) result (assoc result key next-child))))
             value value))

(defn- replace-vector-references [value replacements seen]
  (reduce-kv (fn [result index child]
               (let [next-child (replace-references child replacements seen)]
                 (if (identical? child next-child) result (assoc result index next-child))))
             value value))

(defn- replace-seq-references [value replacements seen rebuild]
  (let [items (vec value)
        replaced (mapv #(replace-references % replacements seen) items)]
    (if (every? true? (map identical? items replaced))
      value
      (rebuild replaced))))

(defn- replace-references [value replacements seen]
  (cond
    (not (reference-value? value)) value
    (.has replacements value) (.get replacements value)
    (.has seen value) value
    :else
    (do
      (.add seen value)
      (cond
        (map? value) (replace-map-references value replacements seen)
        (vector? value) (replace-vector-references value replacements seen)
        (array? value) (replace-seq-references (array-seq value) replacements seen to-array)
        (set? value) (replace-seq-references value replacements seen #(into #{} %))
        (sequential? value) (replace-seq-references value replacements seen seq)
        :else value))))

(defn- event-attribute? [key]
  (boolean (re-find #"^on(?:-|[A-Z])" key)))

(declare normalize-visible-value)

(defn- visible-attributes [attributes]
  (let [entries (cond
                  (map? attributes) attributes
                  (and attributes (object? attributes))
                  (map (fn [key] [key (gobj/get attributes key)])
                       (array-seq (js/Object.keys attributes)))
                  :else [])]
    (->> entries
         (keep (fn [[raw-key value]]
                 (let [key (if (keyword? raw-key) (name raw-key) (str raw-key))]
                   (when (and (not (contains? #{"children" "key" "ref"} key))
                              (not (event-attribute? key))
                              (not (fn? value)))
                     [key (normalize-visible-value value)]))))
         (into (sorted-map)))))

(defn- normalize-visible-value
  ([value] (normalize-visible-value value (js/WeakSet.)))
  ([value seen]
   (cond
     (fn? value) ::function
     (map? value) (into (sorted-map)
                        (map (fn [[key child]]
                               [(str key) (normalize-visible-value child seen)]))
                        value)
     (vector? value) (mapv #(normalize-visible-value % seen) value)
     (set? value) (->> value (map #(normalize-visible-value % seen)) (sort-by pr-str) vec)
     (array? value) (mapv #(normalize-visible-value % seen) (array-seq value))
     (sequential? value) (mapv #(normalize-visible-value % seen) value)
     (and value (object? value)
          (or (identical? (js/Object.getPrototypeOf value) js/Object.prototype)
              (nil? (js/Object.getPrototypeOf value))))
     (if (.has seen value)
       ::cycle
       (do
         (.add seen value)
         (into (sorted-map)
               (map (fn [key] [key (normalize-visible-value (gobj/get value key) seen)]))
               (array-seq (js/Object.keys value)))))
     (or (string? value) (number? value) (keyword? value) (symbol? value)
         (boolean? value) (nil? value)) value
     :else (str value))))

(defonce ^:private hiccup-tag-cache (js/Map.))

(defn- hiccup-tag [tag]
  (let [raw (name tag)]
    (or (.get hiccup-tag-cache raw)
        (let [[_ element-tag id suffix] (re-matches #"([^#.]+)(?:#([^\.]+))?(.*)" raw)
              classes (when (seq suffix) (remove str/blank? (str/split suffix #"\.")))
              descriptor {:tag (or element-tag raw)
                          :id id
                          :classes (vec classes)}]
          (.set hiccup-tag-cache raw descriptor)
          descriptor))))

(defn- react-element? [value]
  (and value (object? value) (some? (gobj/get value "props"))
       (some? (gobj/get value "type"))))

;; A host element whose attributes and children have not been normalized yet.
;; Branch selection only needs the element positions along one route, so the
;; rest of a (possibly very large) render output is never normalized.
(deftype ^:private PendingElement [source form])

(defn- pending-element? [node]
  (instance? PendingElement node))

(defn- flatten-nodes!
  "Append the visible nodes of value to the transient out. Host elements stay
  pending; text and opaque component nodes are final."
  [out value]
  (cond
    (nil? value) out

    (react-element? value)
    (let [type (gobj/get value "type")]
      (cond
        (string? type) (conj! out (PendingElement. :react value))
        ;; A Fragment has no host representation; its visible children occupy
        ;; the surrounding level directly.
        (= "symbol" (js* "typeof ~{}" type))
        (flatten-nodes! out (gobj/get (gobj/get value "props") "children"))
        ;; Nested component elements are not rendered: a selected node inside
        ;; one has a nearer Reagent owner and is analyzed there. Their visible
        ;; arguments (Reagent argv, other props) still identify what they show,
        ;; so a reordered or re-parameterized child is a visible change.
        :else (conj! out {:kind :opaque-component
                          :name (or (gobj/get type "displayName") (gobj/get type "name")
                                    "component")
                          :props (visible-attributes (gobj/get value "props"))})))

    ;; Reagent Hiccup special forms.
    (and (vector? value) (= :<> (first value)))
    (reduce flatten-nodes! out (drop (if (map? (second value)) 2 1) value))

    (and (vector? value) (contains? #{:> :f> :r>} (first value)))
    (let [component (second value)]
      (conj! out {:kind :opaque-component
                  :name (or (some-> component (gobj/get "displayName"))
                            (some-> component (gobj/get "name"))
                            "component")
                  :props {"argv" (normalize-visible-value (vec (drop 2 value)))}}))

    (and (vector? value) (or (keyword? (first value)) (string? (first value))))
    (conj! out (PendingElement. :hiccup value))

    ;; Raw Hiccup component vector, e.g. [row-view id].
    (and (vector? value) (fn? (first value)))
    (conj! out {:kind :opaque-component
                :name (or (gobj/get (first value) "displayName") (gobj/get (first value) "name")
                          "component")
                :props {"argv" (normalize-visible-value (vec (rest value)))}})

    (array? value) (reduce flatten-nodes! out (array-seq value))
    (and (sequential? value) (not (string? value))) (reduce flatten-nodes! out value)
    (or (string? value) (number? value) (keyword? value) (symbol? value))
    (conj! out {:kind :text :text (str value)})
    :else out))

(defn- flat-nodes [value]
  (persistent! (flatten-nodes! (transient []) value)))

(defn- shallow-element
  "Tag, visible attributes, and raw children of a pending host element."
  [^PendingElement node]
  (let [form (.-form node)]
    (if (= :react (.-source node))
      (let [props (gobj/get form "props")]
        {:tag (gobj/get form "type")
         :attrs (visible-attributes props)
         :raw-children (gobj/get props "children")})
      (let [descriptor (hiccup-tag (first form))
            second-value (second form)
            attributes (if (map? second-value) second-value {})
            child-start (if (map? second-value) 2 1)
            attributes (cond-> attributes
                         (and (:id descriptor) (not (contains? attributes :id)))
                         (assoc :id (:id descriptor))
                         (and (seq (:classes descriptor))
                              (not (or (contains? attributes :class)
                                       (contains? attributes :className))))
                         (assoc :class (str/join " " (:classes descriptor))))]
        {:tag (:tag descriptor)
         :attrs (visible-attributes attributes)
         :raw-children (drop child-start form)}))))

(defn- raw-children [^PendingElement node]
  (let [form (.-form node)]
    (if (= :react (.-source node))
      (gobj/get (gobj/get form "props") "children")
      (drop (if (map? (second form)) 2 1) form))))

(declare realize-node)

(defn- realize-nodes [value]
  (mapv realize-node (flat-nodes value)))

(defn- realize-node [node]
  (if (pending-element? node)
    (let [{:keys [tag attrs raw-children]} (shallow-element node)]
      {:kind :element
       :tag tag
       :attrs attrs
       :children (realize-nodes raw-children)})
    node))

(defn normalize-nodes [value]
  (realize-nodes value))

(defn- lazy-flat-nodes
  "Lazy equivalent of flat-nodes, so callers can stop before realizing later
  siblings (often a lazy `for` in the component's render output)."
  [value]
  (lazy-seq
    (cond
      (and (vector? value) (= :<> (first value)))
      (mapcat lazy-flat-nodes (drop (if (map? (second value)) 2 1) value))

      (or (array? value)
          (and (sequential? value) (not (string? value))
               (not (and (vector? value)
                         (or (keyword? (first value)) (string? (first value))
                             (fn? (first value)))))))
      (mapcat lazy-flat-nodes (if (array? value) (array-seq value) value))

      (and (react-element? value)
           (= "symbol" (js* "typeof ~{}" (gobj/get value "type"))))
      (lazy-flat-nodes (gobj/get (gobj/get value "props") "children"))

      :else (flat-nodes value))))

(defn- nth-pending-child [node index]
  (when (and (integer? index) (not (neg? index)))
    (first (drop index (filter pending-element? (lazy-flat-nodes (raw-children node)))))))

(defn- root-matches? [node {:keys [tag id classes]}]
  (and (= (str/lower-case (str tag)) (str/lower-case (str (:tag node))))
       (or (str/blank? id) (= id (get-in node [:attrs "id"])))
       (or (str/blank? classes)
           (= (set (remove str/blank? (str/split classes #"\s+")))
              (set (remove str/blank?
                           (str/split (str (or (get-in node [:attrs "class"])
                                               (get-in node [:attrs "className"])
                                               "")) #"\s+")))))))

(defn- selected-branch [render-value route]
  (let [roots (filterv pending-element? (flat-nodes render-value))
        matches (filterv #(root-matches? (shallow-element %) (:root route)) roots)
        root (cond
               (= 1 (count matches)) (first matches)
               :else nil)]
    (some-> (reduce (fn [node index]
                      (when node (nth-pending-child node index)))
                    root (:indices route))
            realize-node)))

(defn- raw-render-fn
  "Call the component's Reagent render function directly, returning its Hiccup
  instead of React elements. This mirrors reagent.impl.component/wrap-render
  without `as-element`, so only the selected branch is ever converted and lazy
  sequences after it stay unrealized."
  [leaf-component]
  (when-let [{:keys [instance functional?]} (react/reagent-instance leaf-component)]
    (fn []
      (binding [reagent-component/*current-component* instance]
        (let [f (.-reagentRender ^clj instance)]
          (cond
            (true? (.-cljsLegacyRender ^clj instance)) (.call f instance instance)
            functional? (apply f (.-argv ^clj instance))
            :else (.apply f instance (to-array (rest (reagent-component/get-argv instance))))))))))

(defn- oracle-for [render-fn route]
  (let [first-branch (selected-branch (render-fn) route)
        second-branch (selected-branch (render-fn) route)]
    (cond
      (nil? first-branch) {:error "The selected DOM branch was not found in the component output."}
      (not= first-branch second-branch) {:error "The selected component render output is nondeterministic."}
      :else {:render-fn render-fn :route route :baseline first-branch})))

(defn render-oracle [element leaf-component]
  (try
    (let [reaction (:reaction leaf-component)
          reaction-render (and reaction (.-f ^clj reaction))
          route (react/selected-element-route element leaf-component)
          raw (when route
                (when-let [render-fn (raw-render-fn leaf-component)]
                  (let [oracle (try (oracle-for render-fn route) (catch :default _ nil))]
                    (when (and oracle (not (:error oracle))) oracle))))]
      (cond
        (nil? route) {:error "The selected DOM branch could not be mapped to the component output."}
        raw (assoc raw :argv-slot (react/component-argv-slot leaf-component))
        (not (fn? reaction-render)) {:error "The selected component render closure is unavailable."}
        :else (let [oracle (oracle-for reaction-render route)]
                (cond-> oracle
                  (not (:error oracle))
                  (assoc :argv-slot (react/component-argv-slot leaf-component))))))
    (catch :default error
      {:error (str "The selected component could not be rendered safely: "
                   (or (ex-message error) error))})))

(defn- with-counterfactual-state [replay prop-sources oracle f]
  (let [reaction-snapshots
        (reduce-kv (fn [result query reaction]
                     (if (contains? (:values replay) query)
                       (conj result [query reaction (.-state ^clj reaction)])
                       result))
                   [] (:reactions replay))
        slot (:argv-slot oracle)
        original-argv (:value slot)
        next-argv (when slot
                    (if (seq prop-sources)
                      (replace-references original-argv
                                          (replacement-index prop-sources replay)
                                          (js/WeakSet.))
                      original-argv))]
    (try
      (doseq [[query reaction _] reaction-snapshots]
        (set! (.-state ^clj reaction) (get (:values replay) query)))
      (when slot (set! (.-argv ^clj (:target slot)) next-argv))
      (f)
      (finally
        (when slot (set! (.-argv ^clj (:target slot)) original-argv))
        (doseq [[_ reaction state] reaction-snapshots]
          (set! (.-state ^clj reaction) state))))))

(defn- identity-index
  "Collections found in app-db along candidate paths, by identity -> path."
  [app-db paths]
  (let [index (js/Map.)]
    (doseq [path paths
            depth (range (inc (count path)))
            :let [prefix (subvec (vec path) 0 depth)]
            :when (not-any? #(= tracker-wildcard %) prefix)
            :let [value (get-in app-db prefix)]
            :when (and (reference-value? value) (not (.has index value)))]
      (.set index value prefix))
    index))

(defn- track-value
  "Wrap the parts of value that are app-db collections in read trackers.
  Collections built by subscriptions are copied so the app-db values they
  contain are tracked too; lazy sequences stay lazy."
  [reads index value]
  (cond
    (not (reference-value? value)) value
    (.has index value) (tracker/tracked reads (.get index value) value)
    (map? value) (reduce-kv (fn [result k v] (assoc result k (track-value reads index v)))
                            value value)
    (vector? value) (with-meta (mapv #(track-value reads index %) value) (meta value))
    (seq? value) (map #(track-value reads index %) value)
    :else value))

(defn discover-render-reads
  "Render the selected component once with its direct subscription values and
  arguments wrapped in read trackers, and return the app-db paths it reads.
  Subscriptions often return whole entities whose fields only the render
  reads; those fields become counterfactual candidates. Returns [] when the
  render cannot run on tracked values."
  [{:keys [render-fn route argv-slot] :as oracle} reactions app-db candidate-paths]
  (if (or (:error oracle) (not (fn? render-fn)))
    []
    (let [index (identity-index app-db candidate-paths)
          reads (tracker/read-log)
          snapshots (mapv (fn [reaction] [reaction (.-state ^clj reaction)]) reactions)
          original-argv (:value argv-slot)]
      (try
        (doseq [[reaction state] snapshots]
          (set! (.-state ^clj reaction) (track-value reads index state)))
        (when argv-slot
          (set! (.-argv ^clj (:target argv-slot)) (track-value reads index original-argv)))
        (selected-branch (render-fn) route)
        (tracker/recorded-paths reads)
        (catch :default _ [])
        (finally
          (when argv-slot (set! (.-argv ^clj (:target argv-slot)) original-argv))
          (doseq [[reaction state] snapshots]
            (set! (.-state ^clj reaction) state)))))))

(defn- distinct-values [baseline values]
  (distinct (remove #(= baseline %) values)))

(defn- scalar-variants [value]
  (distinct-values
    value
    (cond
      (nil? value) [sentinel false 0 ""]
      (boolean? value) [(not value)]
      (number? value) [0 1 -1 (inc value) (dec value) (- value)
                       js/Number.MAX_SAFE_INTEGER js/Number.MIN_SAFE_INTEGER]
      (string? value) ["" (str value "__re_frame_vertica__")
                       (str "__re_frame_vertica__" value)]
      (keyword? value) [sentinel (keyword (namespace value) (str (name value) "-perturbed"))]
      (symbol? value) ['re-frame.vertica.causal/perturbed]
      :else [sentinel nil])))

(defn- unique-map-key [value]
  (loop [index 0]
    (let [candidate (keyword "re-frame.vertica.causal" (str "perturbed-" index))]
      (if (contains? value candidate)
        (recur (inc index))
        candidate))))

(defn- collection-variants [value]
  (distinct-values
    value
    (cond
      (map? value) (cond-> [(assoc value (unique-map-key value) sentinel)]
                     (seq value) (conj (dissoc value (ffirst value))))
      (vector? value) (cond-> [(conj value sentinel) []]
                        (seq value) (conj (pop value) (vec (reverse value))))
      (set? value) (cond-> [(conj value sentinel) #{}]
                     (seq value) (conj (disj value (first value))))
      (sequential? value) (cond-> [(cons sentinel value) '()]
                            (seq value) (conj (rest value) (reverse value)))
      :else [])))

(defn- value-variants [value]
  (if (coll? value) (collection-variants value) (scalar-variants value)))

(defn- replace-child [parent key replacement]
  (cond
    (map? parent) {:ok? true :value (assoc parent key replacement)}
    (vector? parent)
    (if (and (integer? key) (<= 0 key) (< key (count parent)))
      {:ok? true :value (assoc parent key replacement)}
      {:ok? false :reason "An out-of-range vector lookup cannot be safely materialized."})
    (set? parent)
    {:ok? true :value (if (contains? parent key) (disj parent key) (conj parent key))}
    :else {:ok? false :reason "The candidate path crosses a value that cannot be safely replaced."}))

(defn- rebuild-path [value frames]
  (reduce (fn [child [parent key]]
            (:value (replace-child parent key child)))
          value
          (reverse frames)))

(defn- perturbations [app-db path]
  (if (empty? path)
    {:values (value-variants app-db)}
    (loop [cursor app-db
           remaining path
           frames []]
      (if (= 1 (count remaining))
        (let [key (first remaining)]
          (if (set? cursor)
            (let [{:keys [ok? value reason]} (replace-child cursor key nil)]
              (if ok?
                {:values [(rebuild-path value frames)]}
                {:values [] :reason reason}))
            (let [present? (cond
                             (map? cursor) (contains? cursor key)
                             (vector? cursor) (and (integer? key) (<= 0 key) (< key (count cursor)))
                             :else false)
                  current (when present? (get cursor key))
                  variants (seq (if present? (value-variants current) (scalar-variants nil)))]
              (if-not variants
                {:values [] :reason "No safe counterfactual value exists for this path."}
                (let [first-leaf (replace-child cursor key (first variants))]
                  (if-not (:ok? first-leaf)
                    {:values [] :reason (:reason first-leaf)}
                    {:values
                     (cons (rebuild-path (:value first-leaf) frames)
                           (map (fn [variant]
                                  (-> (replace-child cursor key variant)
                                      :value
                                      (rebuild-path frames)))
                                (next variants)))}))))))
        (let [key (first remaining)
              child (cond
                      (map? cursor) (when (contains? cursor key) (get cursor key))
                      (vector? cursor) (when (and (integer? key) (<= 0 key) (< key (count cursor)))
                                         (get cursor key))
                      :else nil)]
          (if (nil? child)
            {:values [] :reason "The candidate path has no replaceable parent in the current app-db."}
            (recur child (rest remaining) (conj frames [cursor key]))))))))

(defn- unchanged-replay?
  "True when every replayed subscription value equals its baseline. The render
  closure then sees the same inputs, and Reagent (which propagates only values
  that are not `=`) would not re-render the component either."
  [baseline replayed]
  (let [baseline-values (:values baseline)]
    (and (= (:value baseline) (:value replayed))
         (every? (fn [[query value]]
                   (and (contains? baseline-values query)
                        (= value (get baseline-values query))))
                 (:values replayed)))))

(defn- counterfactual-result [{:keys [replay baseline-replay prop-sources oracle]} counterfactual-db]
  (try
    (let [replayed (replay counterfactual-db)]
      (cond
        (not (:complete? replayed))
        {:error (or (:reason replayed) "Subscription replay was incomplete.")}
        (unchanged-replay? baseline-replay replayed)
        {:changed? false}
        :else
        (with-counterfactual-state
          replayed prop-sources oracle
          (fn []
            (let [branch (selected-branch ((:render-fn oracle)) (:route oracle))]
              {:changed? (or (nil? branch) (not= (:baseline oracle) branch))})))))
    (catch :default error
      {:error (or (ex-message error) (str error))})))

(defn classifier
  "Incremental counterfactual classification of candidate app-db paths. Each
  `classify-step!` evaluates at most one counterfactual, so callers can spread
  the work over many event-loop turns. Live state is fully restored after every
  step."
  [{:keys [app-db paths replay prop-sources oracle root-reaction]}]
  (let [setup (delay
                (let [oracle-error (:error oracle)
                      live-root (try @root-reaction (catch :default error error))
                      baseline-replay (when-not oracle-error
                                        (try (replay app-db)
                                             (catch :default error
                                               {:complete? false
                                                :reason (or (ex-message error) (str error))})))]
                  {:baseline-replay baseline-replay
                   :error (or oracle-error
                              (when (and (seq prop-sources) (nil? (:argv-slot oracle)))
                                "The selected component arguments cannot be safely substituted.")
                              (when-not (:complete? baseline-replay)
                                (or (:reason baseline-replay) "Subscription replay was incomplete."))
                              (when (and baseline-replay (not= live-root (:value baseline-replay)))
                                "Subscription replay does not reproduce the live value."))}))]
    {:app-db app-db
     :paths (vec paths)
     :replay replay
     :prop-sources prop-sources
     :oracle oracle
     :setup setup
     ;; {:index next-path :current {:path :remaining :successful :failure}
     ;;  :results {path classification}}
     :progress (atom {:index 0 :current nil :results {}})}))

(defn classifier-done? [{:keys [paths progress]}]
  (let [{:keys [index current]} @progress]
    (and (nil? current) (>= index (count paths)))))

(defn classifier-results [{:keys [progress]}]
  (:results @progress))

(defn- finish-path [progress path classification]
  (swap! progress #(-> % (assoc :current nil) (assoc-in [:results path] classification))))

(defn classify-step!
  "Advance the classifier by one unit of work. Returns true while work remains."
  [{:keys [app-db paths progress setup] :as classifier}]
  (let [{:keys [index current]} @progress]
    (cond
      current
      (let [{:keys [path remaining successful failure]} current]
        ;; Counterfactual databases can be falsey (`false`, `nil`).
        (if (seq remaining)
          (let [result (counterfactual-result
                         (assoc classifier :baseline-replay (:baseline-replay @setup))
                         (first remaining))]
            (cond
              (:changed? result) (finish-path progress path {:status :confirmed})
              (:error result) (swap! progress assoc :current
                                     (assoc current :remaining (next remaining)
                                            :failure (or failure (:error result))))
              :else (swap! progress assoc :current
                           (assoc current :remaining (next remaining)
                                  :successful (inc successful)))))
          (finish-path progress path
                       (cond
                         failure {:status :inconclusive :reason failure}
                         (pos? successful) {:status :rejected}
                         :else {:status :inconclusive
                                :reason "No counterfactual render completed."}))))

      (< index (count paths))
      (let [path (nth paths index)]
        (swap! progress assoc :index (inc index))
        (if-let [setup-error (:error @setup)]
          (finish-path progress path {:status :inconclusive :reason setup-error})
          (let [{databases :values reason :reason} (perturbations app-db path)]
            (if (empty? databases)
              (finish-path progress path {:status :inconclusive :reason reason})
              (swap! progress assoc :current {:path path :remaining (seq databases)
                                              :successful 0 :failure nil}))))))
    (not (classifier-done? classifier))))

(defn classify-paths
  "Classify every candidate path synchronously."
  [options]
  (let [c (classifier options)]
    (while (classify-step! c))
    (classifier-results c)))
