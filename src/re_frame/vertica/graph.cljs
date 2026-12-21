(ns re-frame.vertica.graph
  (:require [re-frame.db :as db]
            [re-frame.subs :as subs]
            [goog.object :as gobj]
            [re-frame.vertica.causal :as causal]
            [re-frame.vertica.react :as react]
            [re-frame.vertica.registry :as registry]
            [re-frame.vertica.sandbox :as sandbox]
            [re-frame.vertica.projection :as projection]
            [re-frame.vertica.shared :as shared]
            [re-frame.vertica.state :as state]
            [re-frame.vertica.tracker :as tracker]))

(defn- add-node [graph id node]
  (update graph :nodes assoc id node))

(defn- add-edge [graph edge]
  (update graph :edges conj edge))

(defn- watched [reaction]
  ;; Field access (not a string key) so Closure advanced renaming of
  ;; reagent.ratom/Reaction's `watching` field is followed.
  (when-let [items (and reaction (.-watching ^clj reaction))]
    (array-seq items)))

(defn- reaction-query [reaction]
  (registry/reaction-query-v reaction))

(defn- query-id [query-v] (first query-v))

(defn- subscription-id [query-v]
  (shared/stable-id :subscription query-v))

(defonce ^:private preview-cache (js/WeakMap.))

(defn- value-preview [value limit]
  (if (coll? value)
    (let [cached (or (.get preview-cache value) {})]
      (if-let [preview (get cached limit)]
        preview
        (let [preview (shared/value-preview value limit)]
          (.set preview-cache value (assoc cached limit preview))
          preview)))
    (shared/value-preview value limit)))

(def ^:dynamic *job-cache*
  "Per-analysis cache (atom) so repeated assembly during a running analysis
  keeps value tokens stable and does not re-print previews."
  nil)

(defn- token-for! [id value]
  (if-let [cache *job-cache*]
    (or (get-in @cache [:tokens id])
        (let [token (state/new-token!)]
          (state/remember-value! token value)
          (swap! cache assoc-in [:tokens id] token)
          token))
    (let [token (state/new-token!)]
      (state/remember-value! token value)
      token)))

(defn- cached [key f]
  (if-let [cache *job-cache*]
    (if-let [entry (find (:values @cache) key)]
      (val entry)
      (let [value (f)]
        (swap! cache assoc-in [:values key] value)
        value))
    (f)))

(defn- path-value [app-db path]
  (let [wildcard-index (first (keep-indexed #(when (= shared/wildcard %2) %1) path))
        concrete (if (nil? wildcard-index) path (subvec path 0 wildcard-index))]
    (get-in app-db concrete)))

(declare replay-subscription-value)

(defn- fallback-value [reaction complete?]
  (reset! complete? false)
  (try @reaction (catch :default error error)))

(defn- resolve-signal [signal ctx reads visiting complete?]
  (cond
    (identical? signal db/app-db) (if reads (tracker/tracked reads [] (:app-db ctx)) (:app-db ctx))
    (reaction-query signal) (replay-subscription-value signal (reaction-query signal) ctx visiting)
    (vector? signal) (mapv #(resolve-signal % ctx reads visiting complete?) signal)
    (map? signal) (reduce-kv (fn [result key value]
                               (assoc result key (resolve-signal value ctx reads visiting complete?)))
                             (empty signal) signal)
    (array? signal) (mapv #(resolve-signal % ctx reads visiting complete?) (array-seq signal))
    (sequential? signal) (doall (map #(resolve-signal % ctx reads visiting complete?) signal))
    (satisfies? IDeref signal) (fallback-value signal complete?)
    :else signal))

(defn- paths-overlap?
  "True when two paths share a prefix (with wildcard matching any segment), so a
  perturbation at one can affect a read at the other."
  [a b]
  (let [n (min (count a) (count b))]
    (loop [i 0]
      (if (< i n)
        (let [sa (nth a i)
              sb (nth b i)]
          (if (or (= sa sb) (= shared/wildcard sa) (= shared/wildcard sb))
            (recur (inc i))
            false))
        true))))

(defn- read-paths-affected?
  "True when any path in `perturbed-paths` can affect a layer-2 subscription
  whose tracked reads are `read-paths`."
  [read-paths perturbed-paths]
  (if (or (nil? read-paths) (nil? perturbed-paths))
    true
    (boolean
      (some (fn [p]
              (some #(paths-overlap? % p) read-paths))
            perturbed-paths))))

(deftype ^:private SubSlot [index])

(def ^:private app-db-sentinel #js {})

(deftype ^:private ReplayStep
  [query reaction fallback? complete? computation-fn dyn-v kind
   sub-slot sub-slots tmpl reads-db? dep-slots read-paths])

(defn- compile-signal-template [signal compile-sub! reads-db? dep-slots complete?]
  (cond
    (identical? signal db/app-db)
    (do (vreset! reads-db? true) app-db-sentinel)

    (reaction-query signal)
    (let [slot (compile-sub! signal (reaction-query signal))]
      (.push dep-slots slot)
      (SubSlot. slot))

    (vector? signal)
    (mapv #(compile-signal-template % compile-sub! reads-db? dep-slots complete?) signal)

    (map? signal)
    (reduce-kv (fn [result key value]
                 (assoc result key (compile-signal-template value compile-sub! reads-db? dep-slots complete?)))
               (empty signal) signal)

    (array? signal)
    (mapv #(compile-signal-template % compile-sub! reads-db? dep-slots complete?) (array-seq signal))

    (sequential? signal)
    (doall (map #(compile-signal-template % compile-sub! reads-db? dep-slots complete?) signal))

    (satisfies? IDeref signal)
    (do (vreset! complete? false) (fallback-value signal complete?))

    :else signal))

(defn- eval-signal-template [tmpl app-db values]
  (cond
    (identical? tmpl app-db-sentinel) app-db
    (instance? SubSlot tmpl) (aget values (.-index ^SubSlot tmpl))
    (vector? tmpl) (mapv #(eval-signal-template % app-db values) tmpl)
    (map? tmpl) (reduce-kv (fn [res k v] (assoc res k (eval-signal-template v app-db values)))
                           (empty tmpl) tmpl)
    (sequential? tmpl) (doall (map #(eval-signal-template % app-db values) tmpl))
    :else tmpl))

(defn- compile-replay-plan
  "Compile the subscription DAG rooted at `reaction`/`query-v` into a flat
  topologically-ordered JS array of ReplayStep objects so counterfactual replays
  do not allocate atoms, re-invoke `input-signals`, or rebuild trace maps."
  [reaction query-v trace-map]
  (let [steps #js []
        query->slot (atom {})
        visiting (atom #{})
        compile-sub!
        (fn compile-sub! [rx q]
          (if-let [existing (get @query->slot q)]
            existing
            (if (contains? @visiting q)
              (let [slot (alength steps)]
                (.push steps (ReplayStep. q rx true false nil nil nil nil nil nil false nil nil))
                (swap! query->slot assoc q slot)
                slot)
              (do
                (swap! visiting conj q)
                (let [registration (get @state/registrations (query-id q))
                      dyn-v (when (and registration (= q (:latest-query registration)))
                              (:latest-dyn registration))
                      signals (if registration
                                (registry/input-signals registration q dyn-v)
                                ::registry/unknown)
                      step
                      (if (or (nil? registration) (= ::registry/unknown signals))
                        (ReplayStep. q rx true false nil nil nil nil nil nil false nil nil)
                        (let [reads-db? (volatile! false)
                              dep-slots #js []
                              complete? (volatile! true)
                              tmpl (compile-signal-template signals compile-sub! reads-db? dep-slots complete?)
                              kind (cond
                                     (identical? tmpl app-db-sentinel) :app-db
                                     (instance? SubSlot tmpl) :sub
                                     (and (vector? tmpl) (every? #(instance? SubSlot %) tmpl)) :sub-vec
                                     :else :general)
                              trace-entry (get trace-map q)
                              read-paths (when (and @reads-db? (:complete? trace-entry)
                                                    (<= (count (:paths trace-entry)) 32))
                                           (:paths trace-entry))]
                          (ReplayStep. q rx false @complete?
                                       (:computation-fn registration) dyn-v kind
                                       (when (= kind :sub) (.-index ^SubSlot tmpl))
                                       (when (= kind :sub-vec)
                                         (let [arr #js []]
                                           (doseq [^SubSlot s tmpl] (.push arr (.-index s)))
                                           arr))
                                       tmpl @reads-db? dep-slots read-paths)))
                      slot (alength steps)]
                  (.push steps step)
                  (swap! query->slot assoc q slot)
                  (swap! visiting disj q)
                  slot)))))]
    (compile-sub! reaction query-v)
    (let [n (alength steps)
          reactions (loop [i 0 acc {}]
                      (if (< i n)
                        (let [^ReplayStep s (aget steps i)]
                          (recur (inc i) (assoc acc (.-query s) (.-reaction s))))
                        acc))
          all-complete? (loop [i 0]
                          (if (< i n)
                            (let [^ReplayStep s (aget steps i)]
                              (if (.-complete? s) (recur (inc i)) false))
                            true))]
      {:steps steps
       :count n
       ;; Per step: collections embedded in its baseline output (see
       ;; `embeds-perturbed?`), filled on first use.
       :embedded (js/Array. n)
       :reactions reactions
       :complete? all-complete?})))

(declare reference-value?)

(defn- embedded-references
  "Identity set of the collections reachable from value, or nil when that
  cannot be known without realizing a lazy sequence."
  [value]
  (let [refs (js/Set.)
        stack #js [value]]
    (loop []
      (if (zero? (alength stack))
        refs
        (let [v (.pop stack)]
          (cond
            (or (not (reference-value? v)) (.has refs v)) (recur)
            (and (instance? LazySeq v) (not (realized? v))) nil
            :else
            (do
              (.add refs v)
              (cond
                (map? v) (reduce-kv (fn [_ _ child] (.push stack child)) nil v)
                (or (vector? v) (set? v)) (reduce (fn [_ child] (.push stack child)) nil v)
                (array? v) (.forEach v (fn [child] (.push stack child)))
                (instance? LazySeq v) (.push stack (seq v))
                ;; Push the tail, not its items: it may be an unrealized LazySeq.
                (seq? v) (do (.push stack (first v)) (.push stack (rest v))))
              (recur))))))))

(defn- embeds-perturbed?
  "True when the baseline output of step i contains (by identity) a collection
  along a perturbed path. Such an output changes even when the step never read
  the perturbed value: a subscription that sorts entities by :rank returns the
  entities, so perturbing their :title changes it."
  [plan i baseline-value baseline-db perturbed-paths]
  (let [cache (:embedded plan)
        refs (or (aget cache i)
                 (let [refs (or (embedded-references baseline-value) ::unknown)]
                   (aset cache i refs)
                   refs))]
    (or (keyword? refs)
        (nil? baseline-db)
        (boolean
          (some (fn [path]
                  (loop [cur baseline-db
                         segs (seq path)]
                    (cond
                      (not (reference-value? cur)) false
                      (.has refs cur) true
                      (nil? segs) false
                      (= shared/wildcard (first segs)) true
                      :else (recur (get cur (first segs)) (next segs)))))
                perturbed-paths)))))

(defn- run-replay-plan
  "Execute a compiled replay plan against `app-db`. When `baseline-values` (a JS
  array from the baseline run over `baseline-db`) is supplied, skips
  subscriptions whose inputs are unchanged, and layer-2 subscriptions whose
  read paths do not overlap `perturbed-paths` and whose output embeds nothing
  along them."
  [plan app-db baseline-values perturbed-paths baseline-db]
  (let [steps (:steps plan)
        n (:count plan)
        values (js/Array. n)
        changed (when baseline-values (js/Uint8Array. n))]
    (loop [i 0
           complete? (:complete? plan)
           any-changed? false]
      (if (< i n)
        (let [^ReplayStep step (aget steps i)]
          (if (.-fallback? step)
            (let [v (try @(.-reaction step) (catch :default error error))]
              (aset values i v)
              (let [ch? (if baseline-values
                          (not (or (identical? v (aget baseline-values i))
                                   (= v (aget baseline-values i))))
                          true)]
                (when changed (aset changed i (if ch? 1 0)))
                (recur (inc i) false (or any-changed? ch?))))
            (let [kind (.-kind step)
                  skip?
                  (and baseline-values
                       (case kind
                         :app-db
                         (and (some? (.-read-paths step))
                              (not (read-paths-affected? (.-read-paths step) perturbed-paths))
                              (not (embeds-perturbed? plan i (aget baseline-values i)
                                                      baseline-db perturbed-paths)))
                         :sub
                         (zero? (aget changed (.-sub-slot step)))
                         :sub-vec
                         (let [slots (.-sub-slots step)
                               m (alength slots)]
                           (loop [j 0]
                             (if (< j m)
                               (if (zero? (aget changed (aget slots j)))
                                 (recur (inc j))
                                 false)
                               true)))
                         :general
                         (and (not (.-reads-db? step))
                              (let [slots (.-dep-slots step)
                                    m (alength slots)]
                                (loop [j 0]
                                  (if (< j m)
                                    (if (zero? (aget changed (aget slots j)))
                                      (recur (inc j))
                                      false)
                                    true))))))]
              (if skip?
                (do
                  (aset values i (aget baseline-values i))
                  (aset changed i 0)
                  (recur (inc i) complete? any-changed?))
                (let [inputs (case kind
                               :app-db app-db
                               :sub (aget values (.-sub-slot step))
                               :sub-vec (let [slots (.-sub-slots step)
                                              m (alength slots)
                                              out (transient [])]
                                          (loop [j 0]
                                            (if (< j m)
                                              (do (conj! out (aget values (aget slots j)))
                                                  (recur (inc j)))
                                              (persistent! out))))
                               :general (eval-signal-template (.-tmpl step) app-db values))
                      f (.-computation-fn step)
                      q (.-query step)
                      dyn-v (.-dyn-v step)
                      res (try
                            #js [true (if (some? dyn-v) (f inputs q dyn-v) (f inputs q))]
                            (catch :default _
                              #js [false (try @(.-reaction step) (catch :default e e))]))
                      ok? (aget res 0)
                      v (aget res 1)]
                  (aset values i v)
                  (let [ch? (if baseline-values
                              (not (or (identical? v (aget baseline-values i))
                                       (= v (aget baseline-values i))))
                              true)]
                    (when changed (aset changed i (if ch? 1 0)))
                    (recur (inc i) (and complete? ok?) (or any-changed? ch?))))))))
        (if (and baseline-values complete? (not any-changed?))
          {:complete? true :unchanged? true}
          (let [values-map (loop [i 0 acc (transient {})]
                             (if (< i n)
                               (let [^ReplayStep s (aget steps i)]
                                 (recur (inc i) (assoc! acc (.-query s) (aget values i))))
                               (persistent! acc)))]
            {:value (when (pos? n) (aget values (dec n)))
             :values values-map
             :values-array values
             :reactions (:reactions plan)
             :complete? complete?
             :unchanged? false
             :reason (when-not complete? "Subscription replay was incomplete.")}))))))

(defn- replay-subscription-value
  [reaction query-v {:keys [memo traces tracking?] :as ctx} visiting]
  (if (contains? @memo query-v)
    (get @memo query-v)
    (if (contains? visiting query-v)
      (let [complete? (or (some-> @traces (get query-v) :complete?) (atom true))]
        (fallback-value reaction complete?))
      (let [reads (when tracking? (tracker/read-log))
            complete? (atom true)]
        (swap! traces assoc query-v {:reads reads :complete? complete? :reaction reaction})
        (if-let [registration (get @state/registrations (query-id query-v))]
          (let [dyn-v (when (= query-v (:latest-query registration)) (:latest-dyn registration))
                signals (registry/input-signals registration query-v dyn-v)]
            (if (= ::registry/unknown signals)
              (fallback-value reaction complete?)
              (try
                (let [inputs (resolve-signal signals ctx reads (conj visiting query-v) complete?)
                      value (if (some? dyn-v)
                              ((:computation-fn registration) inputs query-v dyn-v)
                              ((:computation-fn registration) inputs query-v))]
                  (swap! memo assoc query-v value)
                  value)
                (catch :default _ (fallback-value reaction complete?)))))
          (fallback-value reaction complete?))))))

(defn- trace-subscription
  ([reaction query-v app-db] (trace-subscription reaction query-v app-db true))
  ([reaction query-v app-db tracking?]
   (let [traces (atom {})
         memo (atom {})
         value (replay-subscription-value
                 reaction query-v
                 {:memo memo :traces traces :app-db app-db :tracking? tracking?}
                 #{})
         analyses (into {}
                        (map (fn [[query {:keys [reads complete?]}]]
                               [query {:paths (if reads (tracker/recorded-paths reads) [])
                                       :complete? @complete?}]))
                        @traces)
         complete? (every? :complete? (vals analyses))]
     {:value value
      :values @memo
      :reactions (into {} (map (fn [[query analysis]] [query (:reaction analysis)])) @traces)
      :traces analyses
      :complete? complete?
      :reason (when-not complete? "Subscription replay was incomplete.")})))

(declare add-subscription)

(defn- add-subscription [graph reaction query-v]
  (let [id (subscription-id query-v)]
    (if (contains? (:nodes graph) id)
      graph
      (let [registration (get @state/registrations (query-id query-v))
              value (try @reaction (catch :default error error))
              token (token-for! id value)
              input-reactions (->> (watched reaction)
                                   (keep #(when-let [q (reaction-query %)] [% q])))
              raw-or-missing? (nil? registration)
              preview (cached [:preview id] #(value-preview value 600))
              node {:id id :kind :subscription :label (pr-str query-v)
                    :preview (:text preview) :preview-truncated? (:truncated? preview)
                    :token token
                    :complete? (not raw-or-missing?)
                    :reason (when raw-or-missing?
                              "reg-sub-raw, Subscription alpha, or registration before preload")}]
          (reduce
            (fn [g [input input-query]]
              (let [with-input (add-subscription g input input-query)
                      input-id (subscription-id input-query)]
                  (if (contains? (:nodes with-input) input-id)
                    (add-edge with-input {:from input-id :to id :kind :data-input})
                    with-input)))
            (add-node graph id node) input-reactions)))))

(defn- reference-value? [value]
  (or (coll? value) (array? value)))

(defn- reference-children [value]
  (cond
          (map? value) (vals value)
          (or (vector? value) (set? value)) value
          (array? value) (array-seq value)
          :else []))

(defn- reference-index [values]
  (let [references (js/WeakSet.)]
    (loop [stack (vec values)]
      (if (empty? stack)
        references
        (let [value (peek stack)
              stack (pop stack)]
          (if (or (not (reference-value? value)) (.has references value))
            (recur stack)
            (do
              (.add references value)
              (recur (into stack (reference-children value))))))))))

(defn- contains-indexed-reference? [value references]
  (loop [stack [value]
         seen (js/WeakSet.)]
    (if (empty? stack)
      false
      (let [candidate (peek stack)
            stack (pop stack)]
        (cond
          (not (reference-value? candidate)) (recur stack seen)
          (.has references candidate) true
          (.has seen candidate) (recur stack seen)
          :else (do
                  (.add seen candidate)
                  (recur (into stack (reference-children candidate)) seen)))))))

(defn- component-subscriptions [{:keys [reaction]}]
  (->> (watched reaction)
       (keep (fn [watched-reaction]
               (when-let [query-v (reaction-query watched-reaction)]
                 {:reaction watched-reaction :query query-v})))
       vec))

(defn- prop-id [component-id index]
  (shared/stable-id :prop [component-id index]))

(defn- exact-reference-paths [paths references app-db]
  (->> paths
       (mapcat (fn [path]
                 (map #(subvec (vec path) 0 %) (range 1 (inc (count path))))))
       distinct
       (filter (fn [path]
                 (let [value (path-value app-db path)]
                   (and (reference-value? value) (.has references value)))))
       shared/leaf-paths))

(defn- refine-prop-traces [traces prop-values app-db]
  (let [references (reference-index prop-values)
        exact (into {}
                    (map (fn [[query analysis]]
                           [query (exact-reference-paths (:paths analysis) references app-db)]))
                    traces)]
    (if (some seq (vals exact))
      (reduce-kv (fn [result query analysis]
                   (assoc result query (assoc analysis :paths (get exact query))))
                 {} traces)
      traces)))

(defn- add-discovered-paths
  "Attach each path the render read through this input's value to the trace
  whose paths share its longest proper prefix: a read of [:todos 3 :title]
  belongs with a trace that read [:todos 3 :rank] or [:todos]. A path that
  shares no prefix goes to `root-query`'s trace when `fallback?`, since the
  input's value delivered it."
  [traces root-query discovered fallback?]
  (if (empty? discovered)
    traces
    (let [;; prefix -> queries whose paths start with (or equal) it
          prefixes (persistent!
                     (reduce-kv
                       (fn [index query {:keys [paths]}]
                         (reduce (fn [index path]
                                   (let [path (vec path)]
                                     (reduce (fn [index n]
                                               (let [prefix (subvec path 0 n)]
                                                 (assoc! index prefix
                                                         (conj (get index prefix #{}) query))))
                                             index (range 1 (inc (count path))))))
                                 index paths))
                       (transient {}) traces))
          known (into #{} (comp (mapcat :paths) (map vec)) (vals traces))
          extra (reduce
                  (fn [extra path]
                    (let [path (vec path)]
                      (if (contains? known path)
                        extra
                        (let [targets (or (some #(get prefixes (subvec path 0 %))
                                                (range (dec (count path)) 0 -1))
                                          (when (and fallback? (contains? traces root-query))
                                            #{root-query}))]
                          (reduce #(update %1 %2 (fnil conj []) path) extra targets)))))
                  {} (distinct discovered))]
      (reduce-kv (fn [result query paths]
                   (update-in result [query :paths] #(vec (concat % paths))))
                 traces extra))))

(defn prepare
  "Fast, synchronous part of an analysis: owners, props, subscriptions, and
  read-tracked candidate paths. Counterfactual verification of the candidates
  is advanced separately with `step!`."
  [element]
  (let [{owners :components :keys [warning]} (react/owning-components element)
        app-db @db/app-db
        components (filterv :reaction owners)
        leaf-component (peek components)
        leaf-id (:id leaf-component)
        leaf-arguments (vec (:arguments leaf-component))
        direct-inputs (component-subscriptions leaf-component)
        prop-descriptors (mapv (fn [index value]
                                 {:index index :value value
                                  :id (prop-id leaf-id index)
                                  :references (reference-index [value])})
                               (range) leaf-arguments)
        ancestor-inputs (mapcat component-subscriptions
                                (if (seq components) (pop components) []))
        subscription-prop-sources
        (vec (for [{:keys [id value references]} prop-descriptors
                   {:keys [reaction query]} ancestor-inputs
                   :let [subscription-value (try @reaction (catch :default _ nil))]
                   :when (and (reference-value? value)
                              (contains-indexed-reference? subscription-value references))]
               {:prop-id id :value value :reaction reaction :query query}))
        relevant-inputs
        (-> (reduce (fn [inputs {:keys [reaction query]}]
                      (assoc inputs query {:reaction reaction :direct? true :props []}))
                    {} direct-inputs)
            ((fn [inputs]
               (reduce (fn [result {:keys [reaction query] :as source}]
                         (update result query
                                 (fn [entry]
                                   (-> (or entry {:reaction reaction :direct? false :props []})
                                       (update :props conj source)))))
                       inputs subscription-prop-sources))))
        render-oracle (causal/render-oracle element leaf-component)
        traced
        (mapv
          (fn [[query-v {:keys [reaction direct? props] :as input}]]
            (let [analysis (trace-subscription reaction query-v app-db)
                  trace-map (:traces analysis)]
              (assoc input
                     :query query-v
                     :trace-map trace-map
                     :relevant-traces (if direct?
                                        trace-map
                                        (refine-prop-traces trace-map (map :value props) app-db)))))
          relevant-inputs)
        ;; Fields that only the render reads (e.g. of an entity returned by a
        ;; subscription) become candidates of the trace that reached them.
        discovered (causal/discover-render-reads
                     render-oracle (map :reaction direct-inputs) app-db
                     (->> traced (mapcat #(mapcat :paths (vals (:relevant-traces %)))) distinct))
        discovered-by-query (zipmap (map :query direct-inputs) (:reactions discovered))
        inputs
        (mapv
          (fn [{:keys [query reaction props relevant-traces] :as input}]
            (let [relevant-traces
                  (cond-> (add-discovered-paths relevant-traces query
                                                (get discovered-by-query query) true)
                    ;; Argument reads belong to the inputs that supplied them.
                    (seq props) (add-discovered-paths query (:argv discovered) false))
                  candidate-paths (->> relevant-traces vals (mapcat :paths) distinct vec)
                  plan (delay (compile-replay-plan reaction query (:trace-map input)))
                  baseline-replay (delay (run-replay-plan @plan app-db nil nil nil))]
              (assoc input
                     :relevant-traces relevant-traces
                     :candidate-paths candidate-paths
                     ;; Created on first use so the baseline replay runs inside
                     ;; an analysis slice.
                     :classifier
                     (delay
                       (causal/classifier
                         {:app-db app-db
                          :paths candidate-paths
                          :replay (fn [counterfactual-db]
                                    (if (identical? counterfactual-db app-db)
                                      @baseline-replay
                                      (run-replay-plan @plan counterfactual-db
                                                       (when (:complete? @baseline-replay)
                                                         (:values-array @baseline-replay))
                                                       nil nil)))
                          :replay-with-paths (fn [counterfactual-db perturbed-paths]
                                               (if (identical? counterfactual-db app-db)
                                                 @baseline-replay
                                                 (run-replay-plan @plan counterfactual-db
                                                                  (when (:complete? @baseline-replay)
                                                                    (:values-array @baseline-replay))
                                                                  perturbed-paths app-db)))
                          :prop-sources props
                          :oracle render-oracle
                          :root-reaction reaction})))))
          traced)]
    {:element element
     :app-db app-db
     ;; Inputs of the selected render at preparation time; see `current?`.
     :direct-reactions (mapv :reaction direct-inputs)
     :direct-states (atom (mapv #(.-state ^clj (:reaction %)) direct-inputs))
     :argv (some-> render-oracle :argv-slot :target (#(.-argv ^clj %)))
     :checked-db (atom app-db)
     :warning warning
     :components components
     :leaf-component leaf-component
     :leaf-arguments leaf-arguments
     :prop-descriptors prop-descriptors
     :sourced-prop-ids (set (map :prop-id subscription-prop-sources))
     :inputs inputs
     :render-oracle render-oracle
     :total (reduce + (map #(count (:candidate-paths %)) inputs))
     :cache (atom {})
     ;; Incremental snapshot state; see `assemble`.
     :assembly (atom nil)}))

(defn freshness
  "Whether the analysis still describes the live application.
  :current - the selected render sees the same subscription states and
             arguments, and every candidate app-db path holds the identical
             value, so unrelated app-db changes do not interrupt the analysis.
  :pending - a subscription of the selected render is dirty and Reagent has not
             recomputed it yet; a counterfactual render would recompute it from
             the live app-db, so wait.
  :stale   - the inputs changed; the analysis must restart."
  [{:keys [app-db direct-reactions direct-states argv checked-db inputs render-oracle]}]
  (let [live @db/app-db]
    (cond
      (some #(.-dirty? ^clj %) direct-reactions) :pending

      ;; `=`, like Reagent: a subscription recomputed to an equal value does
      ;; not re-render the component.
      (not (and (let [live-states (mapv #(.-state ^clj %) direct-reactions)]
                  (or (every? true? (map identical? @direct-states live-states))
                      (when (= @direct-states live-states)
                        (reset! direct-states live-states)
                        true)))
                (or (nil? argv)
                    (identical? argv (some-> (:argv-slot render-oracle) :target
                                             (#(.-argv ^clj %)))))))
      :stale

      (identical? live @checked-db) :current

      (every? (fn [{:keys [candidate-paths]}]
                (every? #(identical? (get-in app-db %) (get-in live %)) candidate-paths))
              inputs)
      (do (reset! checked-db live) :current)

      :else :stale)))

(defn done? [ctx]
  (every? #(or (empty? (:candidate-paths %))
               (and (realized? (:classifier %)) (causal/classifier-done? @(:classifier %))))
          (:inputs ctx)))

(defn progress
  "{:done n :total m} counted in candidate paths across all relevant inputs."
  [ctx]
  {:done (reduce + (map (fn [{:keys [classifier]}]
                          (if (realized? classifier)
                            (count (causal/classifier-results @classifier))
                            0))
                        (:inputs ctx)))
   :total (:total ctx)})

(declare absorb!)

(defn step!
  "Run one unit of counterfactual work. Returns true while work remains."
  [ctx]
  (if-let [input (first (remove #(or (empty? (:candidate-paths %))
                                     (and (realized? (:classifier %))
                                          (causal/classifier-done? @(:classifier %))))
                                (:inputs ctx)))]
    (do (causal/classify-step! @(:classifier input))
        ;; Absorbing each step's results here spreads snapshot work across
        ;; the analysis slices instead of piling it onto the next refresh.
        (absorb! ctx)
        (not (done? ctx)))
    false))

;; ---------------------------------------------------------------------------
;; Incremental assembly
;;
;; A snapshot is requested several times per second while an analysis runs.
;; Everything except app-db path nodes is fixed for an analysis, so it is built
;; once; each request then absorbs only the classifications that finished since
;; the previous one. Nodes and edges live in sorted maps keyed by their
;; deterministic order, so no request re-sorts the graph.

(defn- node-sort-key [{:keys [kind label id]}]
  [(get shared/layer-order kind 99) label id])

(defn- edge-sort-key [{:keys [from to kind]}]
  [from to kind])

(defn- graph-base
  "The graph without app-db path nodes, plus, for each input, the nodes that
  existed when the full build added that input's traces (a trace's paths are
  attached only when its subscription node exists by then)."
  [{:keys [element components leaf-component leaf-arguments
           prop-descriptors sourced-prop-ids inputs]}]
  (let [leaf-id (:id leaf-component)
        element-id (react/object-id "element" element)
        initial {:nodes {element-id {:id element-id :kind :element
                                     :label (or (react/element-label element) "No element")
                                     :preview (cached [:preview element-id]
                                                      #(shared/bounded-preview element))
                                     :token (token-for! element-id element)}}
                 :edges #{}}
        with-components
        (reduce
          (fn [graph {:keys [id name reaction adapter]}]
            (add-node graph id
                      {:id id :kind :component :label name
                       :adapter adapter :token (token-for! id reaction)
                       :preview (str (cljs.core/name adapter) " Reagent component")}))
          initial components)
        with-props
        (reduce
          (fn [graph {:keys [id index value]}]
            (let [preview (cached [:preview id] #(value-preview value 600))
                  graph (add-node graph id
                                  {:id id :kind :prop :label (str "arg " (inc index))
                                   :component-name (:name leaf-component)
                                   :argument-index index
                                   :argument-count (count leaf-arguments)
                                   :preview (:text preview)
                                   :preview-truncated? (:truncated? preview)
                                   :complete? (contains? sourced-prop-ids id)
                                   :reason (when-not (contains? sourced-prop-ids id)
                                             "Exact prop value; no identity-preserving subscription source was found.")
                                   :token (token-for! id value)})]
              (add-edge graph {:from id :to leaf-id :kind :render-input})))
          with-components prop-descriptors)
        [with-inputs visible]
        (reduce
          (fn [[graph visible] {:keys [query reaction direct? props relevant-traces]}]
            (let [sub-id (subscription-id query)
                  with-sub (add-subscription graph reaction query)
                  ;; A trace marks its subscription incomplete whether or not
                  ;; any of its paths are verified yet.
                  with-complete
                  (reduce-kv (fn [g trace-query analysis]
                               (let [trace-id (subscription-id trace-query)]
                                 (if (contains? (:nodes g) trace-id)
                                   (update-in g [:nodes trace-id :complete?]
                                              #(and % (:complete? analysis)))
                                   g)))
                             with-sub relevant-traces)
                  with-render (if direct?
                                (add-edge with-complete {:from sub-id :to leaf-id :kind :render-input})
                                with-complete)]
              [(reduce (fn [g {:keys [prop-id]}]
                         (add-edge g {:from sub-id :to prop-id :kind :data-input}))
                       with-render props)
               (conj visible (:nodes with-sub))]))
          [with-props []] inputs)
        component-ids (->> components (map :id) (filter #(contains? (:nodes with-inputs) %)) vec)
        ownership (concat (map (fn [[parent child]]
                                 {:from parent :to child :kind :render-ownership})
                               (partition 2 1 component-ids))
                          (when-let [last-component (peek component-ids)]
                            [{:from last-component :to element-id :kind :render-ownership}]))
        graph (reduce add-edge with-inputs ownership)]
    {:nodes (into (sorted-map) (map (juxt node-sort-key identity)) (vals (:nodes graph)))
     :edges (into (sorted-map) (map (juxt edge-sort-key identity)) (:edges graph))
     :visible visible
     :path-queries (mapv (fn [{:keys [relevant-traces]}]
                           (reduce-kv (fn [index query {:keys [paths]}]
                                        (reduce #(update %1 %2 (fnil conj []) query) index paths))
                                      {} relevant-traces))
                         inputs)
     :cursors (vec (repeat (count inputs) 0))
     ;; path-id -> {:base node :confirmed? bool :input i :reason r}; see
     ;; `absorb-path`.
     :paths {}}))

(defn- path-node-base [app-db id path]
  (let [value (path-value app-db path)
        token (token-for! id value)
        preview (value-preview value 1200)]
    {:id id :kind :app-db-path :label (shared/path-label path)
     :path path
     :association-path (shared/association-path path)
     :specificity (count path)
     :preview (:text preview)
     :preview-truncated? (:truncated? preview)
     :token token}))

(defn- absorb-path
  "Add the verified `path` of input i to the assembly. The node is
  confirmed when any input confirms it; otherwise it is inconclusive with the
  reason of the first input (in input order) that found it inconclusive. This
  is independent of the order in which classifications finish."
  [assembly app-db i path {:keys [status reason]}]
  (let [visible (nth (:visible assembly) i)
        queries (filterv #(contains? visible (subscription-id %))
                         (get (nth (:path-queries assembly) i) path))]
    (if (empty? queries)
      assembly
      (let [id (shared/stable-id :app-db-path path)
            previous (get-in assembly [:paths id])
            ;; Built once per path, even when several inputs verify it.
            base (or (:base previous) (path-node-base app-db id path))
            confirmed? (or (:confirmed? previous) (= :confirmed status))
            [input reason] (if (and (= :inconclusive status)
                                    (or (nil? (:input previous)) (< i (:input previous))))
                             [i reason]
                             [(:input previous) (:reason previous)])
            node (assoc base
                        :evidence (if confirmed? :confirmed :inconclusive)
                        :reason (when-not confirmed? reason))]
        (-> assembly
            (assoc-in [:paths id] {:base base :confirmed? confirmed? :input input :reason reason})
            (update :nodes assoc (node-sort-key node) node)
            (update :edges
                    (fn [edges]
                      (reduce (fn [edges query]
                                (let [edge {:from id :to (subscription-id query) :kind :data-input}]
                                  (assoc edges (edge-sort-key edge) edge)))
                              edges queries))))))))

(defn- absorb-results
  "Absorb the classifications finished since the previous assembly."
  [assembly {:keys [inputs app-db]}]
  (reduce
    (fn [assembly [i {:keys [classifier]}]]
      (if-not (realized? classifier)
        assembly
        (let [log (causal/classifier-log @classifier)
              n (alength log)]
          (loop [j (nth (:cursors assembly) i)
                 assembly assembly]
            (if (< j n)
              (let [[path classification] (aget log j)]
                (recur (inc j)
                       (if (contains? #{:confirmed :inconclusive} (:status classification))
                         (absorb-path assembly app-db i path classification)
                         assembly)))
              (assoc-in assembly [:cursors i] n))))))
    assembly (map-indexed vector inputs)))

(defn- absorb!
  "Bring the incremental snapshot state up to date with the classifier logs."
  [{:keys [assembly cache] :as ctx}]
  (binding [*job-cache* cache]
    (swap! assembly #(absorb-results (or % (graph-base ctx)) ctx))))

(defn assemble
  "Build a snapshot from the paths verified so far. Unverified candidates are
  omitted until their classification completes."
  [{:keys [element app-db warning components cache] :as ctx}]
  (binding [*job-cache* cache]
    (let [{:keys [nodes edges]} (absorb! ctx)
          ordered {:nodes (vec (vals nodes)) :edges (vec (vals edges))}
          app-db-paths (into [] (comp (filter #(= :app-db-path (:kind %))) (map :path))
                             (:nodes ordered))
          _ (reset! state/app-db-paths app-db-paths)
          warnings (vec (concat @state/runtime-warnings
                                (when warning [warning])
                                (when (and element (seq components) (registry/advanced-build?))
                                  [{:code :advanced-build-names
                                    :message "Advanced (release) build: component names are minified by Closure and cannot be recovered."}])
                                (when (and element (empty? components))
                                  [{:code :no-reagent-owner
                                    :message "No supported owning Reagent component was found."}])))
          {:keys [done total]} (progress ctx)]
      (assoc ordered
             :protocol shared/protocol-version
             :revision @state/revision
             :selection-generation @state/selection-generation
             :selection {:label (react/element-label element)}
             :app-db-tree (projection/app-db-tree app-db app-db-paths @state/app-db-expansions)
             :analysis {:running? (not (done? ctx)) :done done :total total}
             :truncated? false
             :warnings warnings))))

(defn snapshot
  "Analyze element synchronously to completion."
  [element]
  (state/reset-values!)
  (sandbox/run
    (fn []
      (let [ctx (prepare element)]
        (while (step! ctx))
        (assemble ctx)))))
