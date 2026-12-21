(ns re-frame.vertica.ui.panel
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [reagent.dom :as rdom]
            [re-frame.vertica.bridge :as bridge]
            [re-frame.vertica.ui.edn-tokenizer :as tokenizer]
            [re-frame.vertica.ui.graph-layout :as layout]
            [re-frame.vertica.ui.protocol :as protocol]
            [re-frame.vertica.shared :as shared]
            [re-frame.vertica.ui.source-args :as source-args]))

(def ^:private poll-interval 150)
(def ^:private minimum-live-update-ms 300)
(def ^:private token-threshold 8000)
(def ^:private component-boxes-setting "re-frame.vertica.component-boxes")
(def ^:private select-element-message "Use Choose to select a Reagent element.")

(defn- class-list [& classes]
  (->> classes
       (mapcat #(if (sequential? %) % [%]))
       (remove nil?)
       vec))

(defn- toggle-set-member [members member]
  (if (contains? members member)
    (disj members member)
    (conj members member)))

(defn- call-encoded-bridge [method arguments]
  (bridge/decode
    (case method
      :capabilities (bridge/capabilities)
      :status (bridge/status)
      :stop-analysis (bridge/stop-analysis)
      :navigate-element (bridge/navigate-element (name (first arguments)))
      :start-picker (bridge/start-picker)
      :stop-picker (bridge/stop-picker)
      :set-component-highlights (bridge/set-component-highlights (first arguments))
      :expand-node (bridge/expand-node (first arguments))
      :expand-app-db-path (apply bridge/expand-app-db-path arguments)
      (throw (js/Error. (str "Unknown panel bridge method: " (name method)))))))

(defn- call-bridge [method & arguments]
  (if (= :snapshot method)
    (bridge/snapshot-data (boolean (first arguments)))
    (call-encoded-bridge method arguments)))

(defn- assoc-changed!
  "Polling refreshes the same values every few hundred milliseconds. Swapping
  in an equal-but-new value would re-render the panel, so skip no-op updates."
  [state k value]
  (when (not= (get @state k) value)
    (swap! state assoc k value)))

;; Fine-grained reads. Rows dereference only the slice they render through
;; r/track, so unrelated state changes (polling, other rows expanding) do not
;; re-render and re-tokenize the whole tree.
(defn- state-value [state k] (get @state k))
(defn- state-in [state path] (get-in @state path))
(defn- state-member? [state k member] (contains? (get @state k) member))

(defn- token-hiccup* [source]
  (map-indexed
    (fn [index {:keys [text type depth]}]
      (if (= :plain type)
        text
        ^{:key index}
        [:span {:class [:edn-token
                        (keyword (str "edn-" (name type)))
                        (when (= :bracket type)
                          (keyword (str "bracket-" (mod depth 6))))]}
         text]))
    (tokenizer/edn-tokens source)))

(defonce ^:private token-cache (js/Map.))
(def ^:private token-cache-limit 5000)

(defn- token-hiccup
  "Tokenized Hiccup per source string. Values repeat across renders and live
  updates, so tokenizing once is enough."
  [source]
  (or (.get token-cache source)
      (let [hiccup (vec (token-hiccup* source))]
        ;; Large deferred values are rendered once; do not pin them in memory.
        (when (< (count source) token-threshold)
          (when (>= (.-size token-cache) token-cache-limit) (.clear token-cache))
          (.set token-cache source hiccup))
        hiccup)))

(defn- split-qualified-name
  "Split `a.b/c` into [\"a.b/\" \"c\"] for display; names are never shortened,
  only the namespace is visually de-emphasized."
  [label]
  (let [label (str label)
        slash (str/last-index-of label "/")]
    (if (and slash (pos? slash) (< slash (dec (count label)))
             (not (re-find #"[\s\[\]{}()\"]" label)))
      [(subs label 0 (inc slash)) (subs label (inc slash))]
      [nil label])))

(defn- qualified-name [label]
  (let [[ns-part name-part] (split-qualified-name label)]
    [:span.qualified-name
     (when ns-part [:span.qualified-ns ns-part])
     [:span.qualified-local name-part]]))

(defn- local-name [label]
  (second (split-qualified-name label)))

(defn- deferred-edn-code [{:keys [inspected-window class-name source attrs]}]
  (r/with-let [tokens (r/atom nil)
               timer (.setTimeout inspected-window
                                  #(reset! tokens (token-hiccup source))
                                  0)]
    (into [:code (merge attrs
                        {:class (class-list class-name (when-not @tokens :tokenizing))})]
          (or @tokens [source]))
    (finally (.clearTimeout inspected-window timer))))

(defn- edn-code
  ([context class-name value] (edn-code context class-name value nil))
  ([context class-name value attrs]
   (let [source (str (or value ""))]
     (if (>= (count source) token-threshold)
       ^{:key source}
       [deferred-edn-code {:inspected-window (:inspected-window context)
                           :class-name class-name
                           :source source
                           :attrs attrs}]
       (into [:code (merge attrs {:class (class-list class-name)})]
             (token-hiccup source))))))

(defn- component-boxes-preference [{:keys [storage]}]
  (not= "false" (when storage (.getItem storage component-boxes-setting))))

(defn- update-component-boxes-button! [{:keys [state]} enabled?]
  (assoc-changed! state :component-highlights? (boolean enabled?)))

(defn- show-error! [{:keys [state]} error]
  (swap! state assoc
         :status-kind :error
         :status-message (or (.-message error) (ex-message error) (str error))))

(defn- set-status-message! [{:keys [state]} kind message]
  (swap! state assoc :status-kind kind :status-message message))

(defn- copy-with-selection!
  "Fallback for insecure (non-localhost http) origins without navigator.clipboard."
  [document text]
  (let [area (.createElement document "textarea")]
    (set! (.-value area) text)
    (.setAttribute area "readonly" "")
    (set! (.. area -style -cssText) "position:fixed;top:0;left:0;opacity:0")
    (.append (.-body document) area)
    (try
      (.select area)
      (when-not (.execCommand document "copy")
        (throw (js/Error. "copy command rejected")))
      (finally (.remove area)))))

(defn- copy-text! [{:keys [inspected-window inspected-document] :as context} text message]
  (-> (js/Promise.resolve nil)
      (.then #(.writeText (.. inspected-window -navigator -clipboard) text))
      (.catch #(copy-with-selection! inspected-document text))
      (.then #(set-status-message! context :ok message))
      (.catch #(show-error! context (js/Error. (str "Clipboard unavailable: " text))))))

(defn- pluralize [n singular plural]
  (str n " " (if (= 1 n) singular plural)))

(defn- selection-summary [sections]
  (let [counts (into {} (map (juxt :kind (comp count :nodes))) sections)]
    (str/join " · "
              [(pluralize (get counts :app-db-path 0) "path" "paths")
               (pluralize (get counts :subscription 0) "subscription" "subscriptions")
               (pluralize (get counts :prop 0) "prop" "props")
               (pluralize (get counts :component 0) "component" "components")])))

(defn- source-basename [url]
  (let [path (first (str/split (str (or url "")) #"[?#]"))
        basename (subs path (inc (or (str/last-index-of path "/") -1)))]
    (try (js/decodeURIComponent basename) (catch :default _ basename))))

(defn- update-source-button! [{:keys [state]} location]
  (swap! state assoc :selected-source-location location))

(defn- apply-cached-argument-names [state graph]
  (update graph :nodes
          (fn [nodes]
            (mapv (fn [node]
                    (if (= :prop (:kind node))
                      (if-let [source-name
                               (get-in state [:argument-name-cache
                                              [(:component-name node) (:argument-count node)]
                                              (:argument-index node)])]
                        (assoc node :label source-name)
                        node)
                      node))
                  nodes))))

(defn- resolve-visible-argument-names! [{:keys [state] :as context}]
  (when (and (:source-resources-ready? @state) (:graph @state))
    (let [requests (->> (get-in @state [:graph :nodes])
                        (filter #(= :prop (:kind %)))
                        (keep (fn [node]
                                (let [key [(:component-name node) (:argument-count node)]]
                                  (when (and (first key)
                                             (int? (second key))
                                             (not (contains? (:argument-name-cache @state) key)))
                                    key))))
                        distinct)]
      (when (seq requests)
        (swap! state update :argument-name-cache
               (fn [cache]
                 (reduce (fn [result [component-name arity :as key]]
                           (assoc result key
                                  (source-args/resolve-argument-names
                                    (:source-index @state) component-name arity)))
                         cache requests)))
        (when-let [render! (:render! context)]
          (render! (:graph @state) {:preserve-scroll? true}))))))

(defn- resolve-selection-source-location! [{:keys [state] :as context}]
  (if (and (:source-resources-ready? @state) (:graph @state))
    (let [graph (:graph @state)
          components (layout/leaf-most-components
                       (filterv #(= :component (:kind %)) (:nodes graph))
                       (:edges graph))
          location (some #(source-args/resolve-source-location
                            (:source-index @state) (:label %))
                         components)]
      (update-source-button! context location))
    (update-source-button! context nil)))

(defn- source-resource? [url]
  (boolean (re-find #"\.(?:map|clj|cljs|cljc)(?:$|[?#])" (str url))))

(defn- resource-content [{:keys [inspected-window]} url]
  (-> (.fetch inspected-window url #js {:credentials "same-origin"})
      (.then (fn [response]
               (if (.-ok response)
                 (.text response)
                 (throw (js/Error. (str "Unable to read " url ": HTTP "
                                        (.-status response)))))))))

(defn- add-source-resource! [{:keys [state] :as context} url force?]
  (if (or (not (source-resource? url))
          (and (not force?) (contains? (:loaded-source-urls @state) url)))
    (js/Promise.resolve nil)
    (-> (resource-content context url)
        (.then (fn [content]
                 (swap! state update :source-index source-args/add-source-resource url content)
                 (swap! state update :loaded-source-urls conj url))))))

(defn- source-map-reference [source]
  (some->> (re-seq #"[#@]\s*sourceMappingURL\s*=\s*([^\s*]+)" (str source))
           last second))

(defn- decode-inline-source-map [{:keys [inspected-window]} url]
  (let [comma (.indexOf url ",")]
    (when (neg? comma) (throw (js/Error. "Invalid inline source map")))
    (let [metadata (subs url 5 comma)
          payload (subs url (inc comma))]
      (if (re-find #";base64(?:;|$)" metadata)
        (let [binary (.atob inspected-window payload)
              bytes (.from js/Uint8Array binary
                           (fn [character] (.charCodeAt character 0)))]
          (.decode (js/TextDecoder.) bytes))
        (js/decodeURIComponent payload)))))

(defn- add-script-source-map! [{:keys [state] :as context} script-url]
  (-> (resource-content context script-url)
      (.then
        (fn [script]
          (when-let [reference (source-map-reference script)]
            (if (str/starts-with? reference "data:")
              (let [url (str script-url ".inline.map")]
                (when-not (contains? (:loaded-source-urls @state) url)
                  (swap! state update :source-index source-args/add-source-resource
                         url (decode-inline-source-map context reference))
                  (swap! state update :loaded-source-urls conj url)))
              (add-source-resource! context (.-href (js/URL. reference script-url)) false)))))))

(defn- discover-resource-urls [{:keys [inspected-document inspected-window]}]
  (let [scripts (keep #(.-src %) (array-seq (.-scripts inspected-document)))
        resources (try (keep #(.-name %)
                             (array-seq (.getEntriesByType (.-performance inspected-window)
                                                           "resource")))
                       (catch :default _ []))]
    (vec (distinct (concat scripts resources)))))

(defn- settle-all [promises]
  (js/Promise.allSettled (clj->js promises)))

(defn- load-source-resources! [{:keys [state] :as context}]
  (if-let [loading (:source-resources-loading @state)]
    loading
    (let [urls (discover-resource-urls context)
          direct (filter source-resource? urls)
          scripts (filter #(re-find #"\.m?js(?:$|[?#])" %) urls)
          loading
          (-> (do
                (swap! state assoc
                       :source-resources-ready? false
                       :source-index {}
                       :loaded-source-urls #{})
                (settle-all (map #(add-source-resource! context % false) direct)))
              (.then (fn [_]
                       (settle-all (map #(add-script-source-map! context %) scripts))))
              (.then (fn [_]
                       (swap! state assoc
                              :argument-name-cache {}
                              :source-resources-ready? true)
                       (resolve-visible-argument-names! context)
                       (resolve-selection-source-location! context)))
              (.catch (fn [_]
                        (swap! state assoc :source-resources-ready? true)))
              (.finally (fn [] (swap! state assoc :source-resources-loading nil))))]
      (swap! state assoc :source-resources-loading loading)
      loading)))

(defonce ^:private leaf-cache (js/WeakMap.))

(defn- cached-leaf-most-components
  "leaf-most-components is a graph walk; rows share few distinct component
  sets, so memoize per graph edges and component ids."
  [components edges]
  (if-not (and (some? edges) (coll? edges))
    (layout/leaf-most-components components edges)
    (let [by-key (or (.get leaf-cache edges)
                     (let [m (js/Map.)] (.set leaf-cache edges m) m))
          key (str/join "\u0000" (sort (map :id components)))]
      (or (.get by-key key)
          (let [leaves (layout/leaf-most-components components edges)]
            (.set by-key key leaves)
            leaves)))))

(defn- component-badges
  ([context components] (component-badges context components false))
  ([{:keys [state]} components compact?]
   (let [leaves (cached-leaf-most-components components
                                             @(r/track state-in state [:graph :edges]))]
     (when (seq leaves)
       (into
         [:span {:class [:component-badges
                         (when compact? :compact-component-badges)]
                 :aria-label (str "Leaf Reagent component: "
                                  (str/join "; " (map :label leaves)))}]
         (if compact?
           (let [labels (map #(or (:label %) "Anonymous component") leaves)]
             [[:span {:class [:component-badge :compact-component-badge]
                      :title (str "Reagent component"
                                  (when (not= 1 (count leaves)) "s")
                                  ": " (str/join "; " labels))}
               (if (= 1 (count leaves)) "C" (str "C×" (count leaves)))]])
           (map (fn [component]
                  ^{:key (:id component)}
                  [:span {:class :component-badge
                          :title (str "Leaf Reagent component: " (:label component))}
                   (if (:label component)
                     (qualified-name (:label component))
                     "Anonymous component")])
                leaves)))))))

(defn- association-index
  "Index association patterns by exact path so each app-db tree row does not
  scan every pattern. Wildcard patterns still need matching."
  [patterns]
  (reduce (fn [index {:keys [path components] :as pattern}]
            (if (some #{shared/association-wildcard} path)
              (update index :wildcard conj pattern)
              (update-in index [:exact path] into components)))
          {:exact {} :wildcard []}
          patterns))

(defn- components-for-db-node [{:keys [state]} node]
  (->> (if-let [{:keys [exact wildcard]} (:app-db-association-index @state)]
         (concat (get exact (:association-path node))
                 (->> wildcard
                      (filter #(layout/app-db-path-matches? (:association-path node) (:path %)))
                      (mapcat :components)))
         (->> (:app-db-association-patterns @state)
              (filter #(layout/app-db-path-matches? (:association-path node) (:path %)))
              (mapcat :components)))
       (reduce #(assoc %1 (:id %2) %2) {})
       vals
       (sort layout/compare-nodes)
       vec))

(defn- db-components [state association-path]
  (components-for-db-node {:state state} {:association-path association-path}))

(defn- tracked-db-components [{:keys [state]} node]
  @(r/track db-components state (:association-path node)))

(declare render! db-node-view)

(defn- toggle-full-value! [{:keys [state] :as context} node showing?]
  (when-not (contains? (:loading-values @state) (:id node))
    (if showing?
      (swap! state update :expanded-values dissoc (:id node))
      (do
        (swap! state update :loading-values conj (:id node))
        (try
          (let [result (call-bridge :expand-node (:token node))]
            (when-not (:ok result)
              (throw (js/Error. (or (:error result) "Unable to expand value"))))
            (swap! state assoc-in [:expanded-values (:id node)]
                   {:token (:token node) :value (:value result)}))
          (catch :default error (show-error! context error))
          (finally (swap! state update :loading-values disj (:id node))))))))

(defn- node-view [{:keys [state] :as context} node section]
  (let [has-value? (boolean (:value section))
        collapsed? (and has-value?
                        @(r/track state-member? state :collapsed-nodes (:id node)))
        expanded @(r/track state-in state [:expanded-values (:id node)])
        showing? (= (:token expanded) (:token node))
        loading? @(r/track state-member? state :loading-values (:id node))
        identity-label (if (= :component (:kind node))
                         (qualified-name (:label node))
                         (edn-code context :node-identity (:label node)))
        value-title (if showing?
                      "Double-click to show the preview"
                      "Double-click to show the complete value")]
    [:article {:class [:node-row
                       (:kind node)
                       (when (false? (:complete? node)) :partial)
                       (when collapsed? :collapsed)]
               :data-node-id (:id node)
               :style {"--depth" (str (min (or (:depth node) 0) 8))}}
     [:div.node-content
      (into
        [:div.identity-cell
         [:div.tree-indent
          [:span.kind-dot]
          (if (= :component (:kind node))
            [:span.node-identity {:title (:label node)} identity-label]
            identity-label)
          (when (false? (:complete? node))
            [:span.partial-mark
             {:title (or (:reason node)
                         "App-db provenance is incomplete for this subscription.")}
             "partial"])]]
        (when (contains? #{:subscription :prop} (:kind node))
          (when-let [badges (component-badges
                              context
                              @(r/track state-in state [:component-associations (:id node)]))]
            [(update-in badges [1 :class] conj :subscription-component-badges)])))
      (when (:value section)
        [:div {:class [:value-cell
                       (when (:preview-truncated? node) :expandable)
                       (when showing? :expanded)
                       (when loading? :loading)]
               :title (when (:preview-truncated? node) value-title)
               :tab-index (when (:preview-truncated? node) 0)
               :aria-busy (when loading? true)
               :on-double-click (when (:preview-truncated? node)
                                  (fn [event]
                                    (.preventDefault event)
                                    (toggle-full-value! context node showing?)))
               :on-key-down (when (:preview-truncated? node)
                              (fn [event]
                                (when (= "Enter" (.-key event))
                                  (.preventDefault event)
                                  (toggle-full-value! context node showing?))))}
         (edn-code context :node-value
                   (if showing? (:value expanded) (or (:preview node) "—")))
         (when (:preview-truncated? node)
           [:button {:type :button
                     :class :value-more
                     :title (if showing?
                              "Show the shortened preview"
                              "Show the complete value")
                     :on-click (fn [event]
                                 (.preventDefault event)
                                 (.stopPropagation event)
                                 (toggle-full-value! context node showing?))}
            (if showing? "Show less" "… Show all")])])]
     (when has-value?
       [:button {:type :button
                 :class :row-toggle
                 :title (if collapsed? "Show value" "Hide value")
                 :aria-label (if collapsed? "Show value" "Hide value")
                 :aria-expanded (not collapsed?)
                 :on-click (fn [event]
                             (.stopPropagation event)
                             (swap! state update :collapsed-nodes
                                    toggle-set-member (:id node)))}
        (if collapsed? "+" "−")])]))

(defn- db-node-state [node]
  (cond
    (= :ellipsis (:kind node)) :ellipsis
    (:exact? node) :exact
    (:touched? node) :ancestor
    :else :context))

(defn- db-collection? [node]
  (contains? #{:map :vector :set} (:kind node)))

(defn- db-path-collapsed? [state default-collapsed? path]
  (let [current @state]
    (or (contains? (:collapsed-db-paths current) path)
        (and default-collapsed?
             (not (contains? (:expanded-default-db-paths current) path))))))

(defn- reset-app-db-view-state! [state]
  (swap! state assoc
         :collapsed-db-paths #{}
         :expanded-default-db-paths #{}
         :expanded-db-values {}))

(defn- toggle-db-node! [{:keys [state]} path collapsed?]
  (if collapsed?
    (swap! state #(-> %
                      (update :collapsed-db-paths disj path)
                      (update :expanded-default-db-paths conj path)))
    (swap! state #(-> %
                      (update :expanded-default-db-paths disj path)
                      (update :collapsed-db-paths conj path)))))

(defn- render-db-value [context text path class-name]
  [:span {:class (class-list :db-tree-value class-name)}
   (edn-code context :db-tree-code text {:data-path path})])

(defn- replace-db-branch [node path replacement]
  (cond
    (= path (:path-label node)) replacement
    (not (db-collection? node)) node
    :else (update node :children
                  (fn [children]
                    (mapv #(update % :node replace-db-branch path replacement) children)))))

(defn- load-more-db-context! [{:keys [state] :as context} path visible-count]
  (when-not (contains? (:loading-db-paths @state) path)
    (swap! state update :loading-db-paths conj path)
    (try
      (let [result (call-bridge :expand-app-db-path path (or visible-count 0))]
        (when-not (:ok result)
          (throw (js/Error. (or (:error result) "Unable to load more app-db context"))))
        (swap! state update-in [:graph :app-db-tree]
               replace-db-branch path (:node result)))
      (catch :default error (show-error! context error))
      (finally (swap! state update :loading-db-paths disj path)))))

(defn- toggle-full-db-value! [{:keys [state] :as context} path showing?]
  (when-not (contains? (:loading-db-paths @state) path)
    (if showing?
      (swap! state update :expanded-db-values dissoc path)
      (do
        (swap! state update :loading-db-paths conj path)
        (try
          (let [result (call-bridge :expand-app-db-path path)]
            (when (or (not (:ok result)) (nil? (:value result)))
              (throw (js/Error. (or (:error result) "Unable to expand app-db value"))))
            (swap! state assoc-in [:expanded-db-values path] (:value result)))
          (catch :default error (show-error! context error))
          (finally (swap! state update :loading-db-paths disj path)))))))

(defn- compact-db-vector-entry [{:keys [state] :as context} node key-label]
  (let [path (or (:path-label node) "[]")
        path-title (str "app-db " path)
        full-value @(r/track state-in state [:expanded-db-values path])
        showing? (some? full-value)
        loading? @(r/track state-member? state :loading-db-paths path)]
    (into
      [:div {:class [:db-vector-entry (db-node-state node)]
             :title path-title}
       (edn-code context [:db-tree-code :db-tree-key :db-vector-key] key-label
                 {:data-path path :title path-title})
       (render-db-value context
                        (if showing? full-value (or (:text node) "nil"))
                        path
                        [:leaf-value (when showing? :expanded)])
       (when (:preview-truncated? node)
         [:button {:type :button
                   :class [:db-value-more (when loading? :loading)]
                   :disabled loading?
                   :title (if showing?
                            (str "Collapse app-db value " path)
                            (str "Show complete app-db value " path))
                   :aria-label (if showing?
                                 (str "Collapse app-db value " path)
                                 (str "Show complete app-db value " path))
                   :on-click #(toggle-full-db-value! context path showing?)}
          (if showing? "Less" "All")])]
      (when-let [badges (component-badges
                          context (tracked-db-components context node) true)]
        [badges]))))

(defn- db-node-children [context node depth]
  (let [children
        (if (= :vector (:kind node))
          (mapcat
            (fn [{:keys [layout entries]}]
              (if (= :compact layout)
                [[:div {:class :db-vector-entries
                        :style {"--db-depth" (str (inc depth))}
                        :key (str "compact-" (:path-label (:node (first entries))))}
                  (for [{:keys [node key]} entries]
                    ^{:key (:path-label node)}
                    [compact-db-vector-entry context node key])]]
                (for [{:keys [node key]} entries]
                  ^{:key (:path-label node)}
                  [db-node-view context node key (inc depth)])))
            (layout/group-db-vector-entries (:children node)))
          (for [{:keys [node key]} (:children node)]
            ^{:key (:path-label node)}
            [db-node-view context node key (inc depth)]))]
    (into [:div.db-tree-children] children)))

(defn- db-node-view
  ([context node] (db-node-view context node nil 0))
  ([{:keys [state] :as context} node key-label depth]
   (let [path (or (:path-label node) "[]")
         collection? (db-collection? node)
         default-collapsed? (and collection? (layout/db-collection-starts-collapsed? node))
         collapsed? (and collection?
                         @(r/track db-path-collapsed? state default-collapsed? path))
         full-value @(r/track state-in state [:expanded-db-values path])
         showing? (some? full-value)
         loading? @(r/track state-member? state :loading-db-paths path)
         toggle-title (str (if collapsed? "Expand " "Collapse ") path)
         line
         (if (= :ellipsis (:kind node))
           [:div {:class :db-tree-line :style {"--db-depth" (str depth)}}
            [:span.db-tree-toggle-spacer]
            [:button {:type :button
                      :class [:db-tree-more (when loading? :loading)]
                      :disabled loading?
                      :title (str "Load more entries from " path)
                      :on-click #(load-more-db-context!
                                   context path (:visible-count node))}
             (or (:text node) "… more")]]
           (into
             [:div {:class :db-tree-line :style {"--db-depth" (str depth)}}
              (if collection?
                [:button {:type :button
                          :class :db-tree-toggle
                          :title toggle-title
                          :aria-label toggle-title
                          :on-click #(toggle-db-node! context path collapsed?)}
                 (if collapsed? "+" "−")]
                [:span.db-tree-toggle-spacer])
              (when (some? key-label)
                (edn-code context [:db-tree-code :db-tree-key] key-label
                          {:data-path path :title (str "app-db " path)}))
              (if (= :summary (:kind node))
                [:button {:type :button
                          :class [:db-tree-summary (when loading? :loading)]
                          :disabled loading?
                          :title (str "Load entries from " path)
                          :aria-label (str "Load entries from " path)
                          :on-click #(load-more-db-context! context path 0)}
                 (or (:text node) "…")]
                (render-db-value
                  context
                  (if collection? (:open node)
                      (if showing? full-value (or (:text node) "nil")))
                  path
                  (if collection? :collection-value :leaf-value)))
              (when (:preview-truncated? node)
                [:button {:type :button
                          :class [:db-value-more (when loading? :loading)]
                          :disabled loading?
                          :title (if showing?
                                   (str "Collapse app-db value " path)
                                   (str "Show complete app-db value " path))
                          :on-click #(toggle-full-db-value! context path showing?)}
                 (if showing? "Show less" "… Show all")])
              (when (and collection? collapsed?)
                [:button {:type :button
                          :class :db-tree-collapsed-mark
                          :title (if default-collapsed?
                                   (str "Expand " path "; all " (:child-count node)
                                        " entries contribute")
                                   (str "Expand " path))
                          :on-click #(toggle-db-node! context path true)}
                 (if default-collapsed?
                   (str "… " (:child-count node) " involved")
                   "…")])
              (when (and (some? key-label) (not= "[]" path))
                [:button {:type :button
                          :class :db-copy-path
                          :title (str "Copy path " path)
                          :aria-label (str "Copy app-db path " path)
                          :on-click #(copy-text! context path (str "Copied " path))}
                 "copy path"])]
             (when-let [badges (component-badges
                                 context (tracked-db-components context node))]
               [badges])))]
     (cond-> [:div {:class [:db-tree-node
                            (db-node-state node)
                            (when collapsed? :collapsed)]}
              line]
       (and collection? (not collapsed?))
       (conj (db-node-children context node depth)
             [:div {:class [:db-tree-line :db-tree-close]
                    :style {"--db-depth" (str depth)}}
              [:span.db-tree-toggle-spacer]
              (render-db-value context (:close node) path :collection-value)])))))

(defn- section-header [{:keys [state]} section collapsed? extra]
  (let [kind (:kind section)
        empty? (empty? (:nodes section))
        title (str (if collapsed? "Expand " "Collapse ") (:title section))]
    [:header.section-header
     [:h2.section-heading
      [:button {:type :button
                :class :section-toggle
                :disabled empty?
                :aria-expanded (and (not empty?) (not collapsed?))
                :title (if empty? (:hint section) title)
                :on-click #(swap! state update :collapsed-sections toggle-set-member kind)}
       [:span.section-chevron (cond empty? "·" collapsed? "▸" :else "▾")]
       [:span.section-title (:title section)]
       [:span.section-count (count (:nodes section))]
       [:span.section-hint (if empty? (:empty section) (:hint section))]]]
     extra]))

(defn- section-classes [section collapsed? & more]
  (class-list :graph-section (:kind section)
              (when (empty? (:nodes section)) :empty-section)
              (when collapsed? :collapsed-section)
              more))

(defn- app-db-section [{:keys [state] :as context} section app-db-tree analysis]
  (let [collapsed? @(r/track state-member? state :collapsed-sections (:kind section))
        running? (:running? analysis)
        total (max 1 (or (:total analysis) 0))
        done (or (:done analysis) 0)]
    [:section {:id (str "section-" (name (:kind section)))
               :class (section-classes section collapsed? :db-tree-section
                                       (when running? :verifying))}
     [section-header context section collapsed?
      (when running?
        [:span.section-progress
         {:title "Candidate app-db paths are verified in the background; confirmed paths appear as they are found."}
         [:span.progress-track
          [:span.progress-fill {:style {:width (str (* 100 (/ done total)) "%")}}]]
         (str "verifying " done "/" (:total analysis))])]
     (when (and (not collapsed?) (seq (:nodes section)) app-db-tree)
       [:div.db-tree [db-node-view context app-db-tree]])]))

(defn- section-view [{:keys [state] :as context} section graph]
  (if (= :app-db-path (:kind section))
    [app-db-section context section (:app-db-tree graph) (:analysis graph)]
    (let [collapsed-levels (when (:levels section)
                             @(r/track state-value state :collapsed-subscription-levels))
          collapsed? @(r/track state-member? state :collapsed-sections (:kind section))]
      [:section {:id (str "section-" (name (:kind section)))
                 :class (section-classes section collapsed?
                                         (if (:value section) :has-values :single-column))}
       [section-header context section collapsed? nil]
       (when (and (not collapsed?) (seq (:nodes section)) (:value section))
         [:div.column-headings
          [:span.identity-heading (:identity section)]
          [:span.value-heading (:value section)]])
       (when (and (not collapsed?) (seq (:nodes section)))
         (if (:levels section)
           (into
             [:<>]
             (map
               (fn [{:keys [level nodes]}]
                 (let [collapsed? (contains? collapsed-levels level)]
                   ^{:key level}
                   [:div {:class [:subscription-level (when collapsed? :collapsed)]}
                    [:button {:type :button
                              :class :level-header
                              :title (str (if collapsed? "Expand" "Collapse")
                                          " subscription level " level)
                              :aria-expanded (not collapsed?)
                              :on-click #(swap! state update :collapsed-subscription-levels
                                                toggle-set-member level)}
                     [:span.level-chevron (if collapsed? "▸" "▾")]
                     [:span.level-title (str "LEVEL " level)]
                     [:span.level-count (count nodes)]
                     [:span.level-caption
                      (if (zero? level) "read by the component" "input subscriptions")]
                     (when collapsed?
                       [:span.level-preview
                        (str/join "  " (map :label nodes))])]
                    (when-not collapsed?
                      (into [:div.section-rows]
                            (map (fn [node]
                                   ^{:key (:id node)} [node-view context node section])
                                 nodes)))]))
               (:levels section)))
           (into [:div.section-rows]
                 (map (fn [node]
                        ^{:key (:id node)} [node-view context node section])
                      (:nodes section)))))])))

(defn- sync-subscription-level-state! [state sections nodes]
  (let [selection-id (:id (first (filter #(= :element (:kind %)) nodes)))
        previous-selection (:subscription-selection-id @state)
        levels (set (map :level (:levels (first (filter #(= :subscription (:kind %)) sections)))))]
    (when (not= selection-id previous-selection)
      (swap! state assoc
             :subscription-selection-id selection-id
             :subscription-levels-initialized? false))
    (if-not (:subscription-levels-initialized? @state)
      (swap! state assoc
             :collapsed-subscription-levels (disj levels 0)
             :subscription-levels-initialized? true)
      (swap! state
             (fn [current]
               (let [known (:known-subscription-levels current)
                     retained (set (filter levels (:collapsed-subscription-levels current)))
                     added (set (filter #(and (not= 0 %) (not (contains? known %))) levels))]
                 (assoc current :collapsed-subscription-levels (into retained added))))))
    (swap! state assoc :known-subscription-levels levels)))

(defn- update-navigation! [{:keys [state]} navigation]
  (assoc-changed! state :navigation (or navigation {})))

(defn- render!
  ([context graph] (render! context graph {}))
  ([{:keys [state canvas] :as context} next-graph {:keys [preserve-scroll?]}]
   (let [canvas-element @canvas
         next-graph (apply-cached-argument-names @state next-graph)
         nodes (or (:nodes next-graph) [])
         edges (or (:edges next-graph) [])
         sections (layout/build-sections nodes edges)
         selected (get-in next-graph [:selection :label])
         has-selection? (or selected
                            (some #(and (= :element (:kind %))
                                        (not= "No element" (:label %))) nodes))
         next-generation (:selection-generation next-graph)]
     (swap! state assoc
            :graph next-graph
            :sections sections
            :has-selection? (boolean has-selection?)
            :empty-message select-element-message
            :navigation (or (:navigation next-graph) {}))
     (sync-subscription-level-state! state sections nodes)
     (let [associations (layout/build-component-associations nodes edges)
           patterns (->> nodes
                         (filter #(and (= :app-db-path (:kind %))
                                       (contains? associations (:id %))))
                         (mapv (fn [node]
                                 {:path (:association-path node)
                                  :components (get associations (:id node))})))]
       (swap! state assoc
              :component-associations associations
              :app-db-association-patterns patterns
              :app-db-association-index (association-index patterns)))
     (when (and (number? next-generation)
                (not= next-generation (:db-selection-generation @state)))
       (reset-app-db-view-state! state)
       (swap! state assoc :db-selection-generation next-generation))
     (swap! state update :collapsed-nodes
            #(set (filter (set (map :id nodes)) %)))
     (swap! state update :expanded-values
            (fn [expanded]
              (let [by-id (into {} (map (juxt :id identity)) nodes)]
                (into {} (filter (fn [[id cached]]
                                   (= (:token cached) (:token (get by-id id))))) expanded))))
     (let [;; Without a selection, "no fiber"-style warnings describe the
           ;; absent element rather than a problem.
           warnings (when has-selection? (:warnings next-graph))
           {:keys [running? done total]} (:analysis next-graph)]
       (swap! state assoc
              :status-kind (cond (seq warnings) :warn running? :busy :else :ok)
              :status-message
              (cond
                (not has-selection?) "Connected · choose an element to inspect"
                (seq warnings) (str/join " · " (map :message warnings))
                running? (str "Verifying app-db paths " done "/" total)
                :else (str "Connected · " (selection-summary sections)))))
     (when (and (not preserve-scroll?)
                canvas-element
                (not= selected (:last-selection @state)))
       (.scrollTo canvas-element #js {:top 0 :left 0}))
     (swap! state assoc :last-selection selected)
     (resolve-visible-argument-names! context)
     (resolve-selection-source-location! context))))

(defn- render-snapshot!
  ([context graph] (render-snapshot! context graph {}))
  ([{:keys [state] :as context} graph options]
   (when graph
     (let [next-revision (:revision graph)]
       (when-not (and (number? next-revision)
                      (< next-revision (:revision @state)))
         (render! context graph options)
         (when (number? next-revision)
           (swap! state assoc :revision next-revision)))))))

(defn- after-next-paint! [inspected-window f]
  (if (fn? (.-requestAnimationFrame inspected-window))
    (.requestAnimationFrame inspected-window
                            (fn [_] (.setTimeout inspected-window f 0)))
    (.setTimeout inspected-window f 0)))

(defn- request-snapshot!
  ([context revision] (request-snapshot! context revision {}))
  ([{:keys [state inspected-window] :as context} revision {:keys [quiet? restart?] :as options}]
   (if (:snapshot-running? @state)
     (js/Promise.resolve false)
     (do
       (if quiet?
         ;; Live progress of the running analysis: no loading state.
         (swap! state assoc :snapshot-running? true)
         (swap! state assoc
                :snapshot-running? true
                :status-kind :busy
                :status-message "Analyzing selected element…"
                :empty-message "Analyzing selected element…"))
       (js/Promise.
         (fn [resolve _]
           (after-next-paint!
             inspected-window
             (fn []
               (if-not (:running? @state)
                 (do
                   (swap! state assoc :snapshot-running? false)
                   (resolve false))
                 (try
                   (let [started (js/performance.now)]
                     (render-snapshot! context (call-bridge :snapshot restart?) options)
                     ;; Measure through the Reagent re-render so live updates
                     ;; are spaced relative to their real cost.
                     (r/after-render
                       #(swap! state assoc
                               :live-update-cost (- (js/performance.now) started)
                               :last-live-update (js/performance.now))))
                   (swap! state assoc :failed-revision nil)
                   (resolve true)
                   (catch :default error
                     (swap! state assoc :failed-revision revision)
                     (show-error! context error)
                     (resolve false))
                   (finally
                     (swap! state assoc :snapshot-running? false))))))))))))

(defn- update-bridge-state! [{:keys [state] :as context} ready? message]
  (swap! state assoc :bridge-ready? ready?)
  (if-not ready?
    (do
      (swap! state assoc
             :graph nil
             :sections []
             :revision -1
             :db-selection-generation nil
             :has-selection? false
             :empty-message
             "This app may be missing re-frame.vertica.preload. Add it to the development build, restart the build, and reload the page.")
      (reset-app-db-view-state! state)
      (update-source-button! context nil))
    (when-not (:graph @state)
      (swap! state assoc :has-selection? false :empty-message select-element-message)))
  (when (seq message)
    (swap! state assoc :status-kind (if ready? :warn :error) :status-message message))
  (update-navigation! context (get-in @state [:graph :navigation])))

(defn- navigate-selected! [{:keys [state] :as context} direction]
  (when-not (:navigation-running? @state)
    (swap! state assoc :navigation-running? true)
    (update-navigation! context (get-in @state [:graph :navigation]))
    (try
      (let [result (call-bridge :navigate-element direction)]
        (when (false? (:ok result))
          (update-navigation! context (:navigation result))
          (throw (js/Error. (or (:error result) "Unable to navigate the element tree"))))
        (render-snapshot! context result))
      (catch :default error (show-error! context error))
      (finally
        (swap! state assoc :navigation-running? false)
        (update-navigation! context (get-in @state [:graph :navigation]))))))

(defn- connect! [{:keys [state] :as context}]
  (when-not (:connection-running? @state)
    (swap! state assoc :connection-running? true)
    (try
      (let [capabilities (call-bridge :capabilities)
            message (protocol/compatibility-message capabilities)]
        (if (not= protocol/protocol-version (:protocol capabilities))
          (update-bridge-state! context false message)
          (do
            (update-bridge-state! context true message)
            (load-source-resources! context)
            (let [status (call-bridge :set-component-highlights
                                      (component-boxes-preference context))]
              (update-component-boxes-button!
                context (boolean (:component-highlights status)))))))
      (catch :default error
        (update-bridge-state! context false (or (.-message error) (str error))))
      (finally (swap! state assoc :connection-running? false)))))

(defn- refresh-inspector! [{:keys [state] :as context}]
  (when-not (:refresh-running? @state)
    (swap! state assoc
           :refresh-running? true
           :status-kind :busy
           :status-message "Refreshing provenance and source maps…")
    (-> (load-source-resources! context)
        (.then (fn [_]
                 (swap! state assoc :failed-revision nil)
                 (request-snapshot! context nil {:preserve-scroll? true :restart? true})))
        (.catch #(show-error! context %))
        (.finally (fn []
                    (swap! state assoc :refresh-running? false))))))

(declare poll!)

(defn- schedule-poll! [{:keys [state inspected-window] :as context}]
  (when (:running? @state)
    (swap! state assoc :poll-timer
           (.setTimeout inspected-window #(poll! context) poll-interval))))

(defn- poll! [{:keys [state on-picking-change] :as context}]
  (try
    (if-not (:bridge-ready? @state)
      (connect! context)
      (let [status (call-bridge :status)]
        (if-not status
          (update-bridge-state! context false (protocol/compatibility-message nil))
          (do
            (assoc-changed! state :picker-active? (boolean (:picker-active status)))
            (assoc-changed! state :hover-label (when (:picker-active status) (:selection status)))
            (on-picking-change (boolean (:picker-active status)))
            (update-component-boxes-button!
              context (boolean (:component-highlights status)))
            (update-navigation! context (:navigation status))
            ;; Choose mode bumps the revision on every hovered element. Running
            ;; the synchronous analysis for each would stall pointer handling,
            ;; so analysis waits until an element is locked or picking ends.
            (when (and (not (:picker-active status))
                       (not= (:revision status) (:revision @state))
                       (not= (:revision status) (:failed-revision @state)))
              (let [same-selection? (and (some? (:graph @state))
                                         (= (:selection-generation status)
                                            (get-in @state [:graph :selection-generation])))
                    {:keys [live-update-cost last-live-update]} @state
                    throttled? (and same-selection?
                                    last-live-update
                                    (< (- (js/performance.now) last-live-update)
                                       (max minimum-live-update-ms
                                            (* 4 (or live-update-cost 0)))))]
                ;; A throttled revision stays unseen and is fetched by a later poll.
                (when-not throttled?
                  (request-snapshot! context (:revision status)
                                     {:quiet? same-selection?
                                      :preserve-scroll? same-selection?}))))))))
    (catch :default error
      (show-error! context error))
    (finally (schedule-poll! context))))

(defn start! [{:keys [state inspected-window] :as context}]
  (when-not (:running? @state)
    (swap! state assoc :running? true)
    (connect! context)
    (when-let [timer (:poll-timer @state)] (.clearTimeout inspected-window timer))
    (schedule-poll! context)))

(defn stop! [{:keys [state inspected-window on-picking-change]}]
  (swap! state assoc :running? false :picker-active? false :snapshot-running? false)
  (when-let [timer (:poll-timer @state)] (.clearTimeout inspected-window timer))
  (swap! state assoc :poll-timer nil)
  (on-picking-change false)
  (try (call-bridge :stop-picker) (catch :default _))
  (try (call-bridge :stop-analysis) (catch :default _))
  (try (call-bridge :set-component-highlights false) (catch :default _)))

(defn set-floating! [{:keys [state]} floating?]
  (swap! state assoc :floating? (boolean floating?)))

(defn set-status! [{:keys [state]} message]
  (swap! state assoc :status-kind :warn :status-message message))

(defn- open-selected-source! [{:keys [state open-source] :as context}]
  (when-let [location (:selected-source-location @state)]
    (try
      (open-source (:url location) location)
      (catch :default error (show-error! context error)))))

(defn- toggle-component-boxes! [{:keys [state storage] :as context}]
  (let [enabled? (not (:component-highlights? @state))]
    (when storage
      (try (.setItem storage component-boxes-setting (str enabled?))
           (catch :default _)))
    (update-component-boxes-button! context enabled?)
    (try
      (let [status (call-bridge :set-component-highlights enabled?)]
        (update-component-boxes-button!
          context (boolean (:component-highlights status))))
      (catch :default error (show-error! context error)))))

(defn- toggle-picker! [{:keys [state on-picking-change] :as context}]
  (try
    (let [status (call-bridge (if (:picker-active? @state)
                                :stop-picker
                                :start-picker))
          active? (boolean (:picker-active status))]
      (swap! state assoc :picker-active? active?)
      (update-component-boxes-button!
        context (boolean (:component-highlights status)))
      (update-navigation! context (:navigation status))
      (on-picking-change active?))
    (catch :default error (show-error! context error))))

(def ^:private navigation-controls
  [[:parent "↑" "Select parent element" "Alt+ArrowUp"]
   [:child "↓" "Select first child element" "Alt+ArrowDown"]
   [:previous "←" "Select previous sibling" "Alt+ArrowLeft"]
   [:next "→" "Select next sibling" "Alt+ArrowRight"]])

(def ^:private navigation-keys
  {"ArrowUp" :parent "ArrowDown" :child "ArrowLeft" :previous "ArrowRight" :next})

(defn- reveal-section! [{:keys [state canvas]} kind]
  (swap! state update :collapsed-sections disj kind)
  (r/after-render
    #(when-let [section (some-> @canvas (.querySelector (str "#section-" (name kind))))]
       (.scrollIntoView section #js {:block "start" :behavior "smooth"}))))

(defn- editable-target? [event]
  (let [target (.-target event)
        tag (some-> target .-tagName str/lower-case)]
    (or (contains? #{"input" "textarea" "select"} tag)
        (some-> target .-isContentEditable))))

(defn- panel-key-down! [{:keys [state] :as context} event]
  (when-not (or (.-ctrlKey event) (.-metaKey event) (editable-target? event))
    (let [key (.-key event)
          {:keys [bridge-ready? picker-active? snapshot-running? navigation]} @state
          action (cond
                   (not bridge-ready?) nil
                   (and (.-altKey event) (navigation-keys key))
                   (let [direction (navigation-keys key)]
                     (when (and (get navigation direction) (not snapshot-running?))
                       #(navigate-selected! context direction)))
                   (.-altKey event) nil
                   (and (= "Escape" key) picker-active?) #(toggle-picker! context)
                   (and (= "c" key) (not snapshot-running?)) #(toggle-picker! context)
                   (= "r" key) #(refresh-inspector! context)
                   (= "b" key) #(toggle-component-boxes! context))]
      (when action
        (.preventDefault event)
        (.stopPropagation event)
        (action)))))

(defn- toolbar-button [attrs icon label]
  [:button (merge {:type :button} attrs)
   [:span.button-icon {:aria-hidden true} icon]
   [:span.button-label label]])

(defn- section-by-kind [sections kind]
  (first (filter #(= kind (:kind %)) sections)))

(defn- owner-breadcrumbs [components element-label]
  (let [outer-first (vec (reverse components))
        shown (if (> (count outer-first) 4)
                (concat [(first outer-first) ::elided] (take-last 3 outer-first))
                outer-first)]
    (into [:nav.breadcrumbs {:aria-label "Render owners of the selected element"
                             :title (str/join " › " (concat (map :label outer-first)
                                                            [element-label]))}]
          (concat
            (map-indexed
              (fn [index component]
                ^{:key index}
                [:span.crumb
                 (if (= ::elided component)
                   [:span.crumb-elided "…"]
                   [:span.crumb-component {:title (:label component)}
                    (or (local-name (:label component)) "anonymous")])
                 [:span.crumb-separator {:aria-hidden true} "›"]])
              shown)
            [^{:key "element"} [:code.crumb-element element-label]]))))

(defn- flow-strip [context sections graph]
  (let [analysis (:analysis graph)
        partial (count (filter #(false? (:complete? %))
                               (:nodes (section-by-kind sections :subscription))))]
    (into [:nav.flow-strip {:aria-label "Jump to a section"}]
          (concat
            (map-indexed
              (fn [index kind]
                (let [section (section-by-kind sections kind)
                      n (count (:nodes section))
                      verifying? (and (= :app-db-path kind) (:running? analysis))]
                  ^{:key kind}
                  [:<>
                   (when (pos? index) [:span.flow-arrow {:aria-hidden true} "→"])
                   [:button {:type :button
                             :class [:flow-chip kind
                                     (when (zero? n) :empty-chip)
                                     (when verifying? :verifying)]
                             :title (str (:title section) ": " n
                                         (when verifying? " (verifying…)")
                                         " · " (:hint section))
                             :on-click #(reveal-section! context kind)}
                    [:span.flow-chip-count n]
                    [:span.flow-chip-label (:short section)]]]))
              layout/section-order)
            (when (pos? partial)
              [^{:key "partial"}
               [:button {:type :button
                         :class :flow-warning
                         :title "Some subscriptions have incomplete app-db provenance; see the marked rows."
                         :on-click #(reveal-section! context :subscription)}
                (str "⚠ " partial " partial")]])))))

(defn- selection-bar [{:keys [state] :as context} sections graph]
  (let [{:keys [selected-source-location]} @state
        components (:nodes (section-by-kind sections :component))
        element-label (or (get-in graph [:selection :label])
                          (:label (first (:nodes (section-by-kind sections :element)))))
        source-title (when selected-source-location
                       (str "Open " (:component-name selected-source-location)
                            " at " (:url selected-source-location)
                            ":" (:line selected-source-location)
                            ":" (:column selected-source-location)))]
    [:div#selection-bar
     [:div.selection-line
      [owner-breadcrumbs components element-label]
      [:button#open-source
       {:type :button
        :hidden (nil? selected-source-location)
        :title source-title
        :aria-label source-title
        :on-click #(open-selected-source! context)}
       (when selected-source-location
         (str "↗ " (source-basename (:url selected-source-location))
              ":" (:line selected-source-location)))]]
     [flow-strip context sections graph]]))

(defn- empty-view [{:keys [state] :as context}]
  (let [{:keys [bridge-ready? empty-message picker-active? snapshot-running? hover-label]}
        @state]
    [:div#empty
     (cond
       (not bridge-ready?)
       [:div.empty-card.empty-warning
        [:div.empty-mark "!"]
        [:h2 "Inspector not connected"]
        [:p empty-message]]

       snapshot-running?
       [:div.empty-card
        [:div.empty-mark.spinning "◌"]
        [:h2 "Analyzing selected element…"]
        [:p "Tracing components, props and subscriptions."]]

       picker-active?
       [:div.empty-card.picking
        [:div.empty-mark "⌖"]
        [:h2 "Click an element in the page"]
        [:p (if hover-label
              [:<> "Hovering " [:code hover-label]]
              "Hover a Reagent element to highlight it.")]
        [:button.primary {:type :button :on-click #(toggle-picker! context)}
         "Cancel (Esc)"]]

       :else
       [:div.empty-card
        [:div.empty-mark "⌖"]
        [:h2 "Inspect a Reagent element"]
        [:p "Pick any element in the page to see the app-db paths, subscriptions, "
         "props and components that produce it."]
        [:button.primary {:type :button :on-click #(toggle-picker! context)}
         "⌖ Choose element"]
        [:ol.empty-flow {:aria-label "Traced layers"}
         (for [kind layout/section-order]
           ^{:key kind}
           [:li {:class kind} (get-in layout/section-meta [kind :short])])]
        [:p.empty-keys
         [:kbd "Ctrl"] "+" [:kbd "Shift"] "+" [:kbd "V"] " toggles the panel · "
         [:kbd "C"] " choose · " [:kbd "R"] " refresh · "
         [:kbd "Alt"] "+" [:kbd "↑↓←→"] " walk the DOM"]])]))

(defn- activity-bar [{:keys [graph refresh-running? snapshot-running?]}]
  (let [{:keys [running? done total]} (:analysis graph)]
    (cond
      (or refresh-running? (and snapshot-running? (not running?)))
      [:div.activity-bar.indeterminate {:aria-hidden true} [:span]]

      running?
      [:div.activity-bar {:aria-hidden true}
       [:span {:style {:width (str (* 100 (/ (or done 0) (max 1 (or total 0)))) "%")}}]])))

(defn- panel-view
  [{:keys [state canvas on-close on-detach on-resize-start on-resize-key-down
           on-resize-double-click]
    :as context}]
  (let [{:keys [bridge-ready? component-highlights? floating? graph
                has-selection? navigation navigation-running? picker-active?
                refresh-running? sections snapshot-running? status-kind
                status-message]
         :as current}
        @state
        detach-title (if floating?
                       "Attach the panel to the application"
                       "Detach the panel into a floating window")]
    [:div {:class [:panel-shell (when-not bridge-ready? :preload-missing)]
           :tab-index -1
           :on-key-down #(panel-key-down! context %)}
     (when-not floating?
       [:div {:class :panel-resize-handle
              :role :separator
              :aria-label "Resize inspector panel"
              :aria-orientation :vertical
              :tab-index 0
              :title "Drag to resize · Double-click to maximize"
              :on-pointer-down on-resize-start
              :on-key-down on-resize-key-down
              :on-double-click on-resize-double-click}])
     [:header.toolbar
      [:div.brand {:title "re-frame.vertica"}
       [:span.brand-mark {:aria-hidden true} "◆"]
       [:strong "re-frame.vertica"]]
      [toolbar-button
       {:id :choose
        :class :primary
        :data-active picker-active?
        :aria-pressed (boolean picker-active?)
        :aria-keyshortcuts "C"
        :disabled (or (not bridge-ready?) snapshot-running?)
        :title (if picker-active?
                 "Cancel choosing (Esc)"
                 "Choose an element in the page (C)")
        :on-click #(toggle-picker! context)}
       (if picker-active? "×" "⌖")
       (if picker-active? "Cancel" "Choose")]
      [:div#tree-nav {:role :group :aria-label "Navigate selected DOM element"}
       (for [[direction label title shortcut] navigation-controls]
         ^{:key direction}
         [:button {:type :button
                   :data-direction direction
                   :title (str title " (" (str/replace shortcut "Arrow" "") ")")
                   :aria-label title
                   :aria-keyshortcuts shortcut
                   :disabled (or (not bridge-ready?)
                                 snapshot-running?
                                 navigation-running?
                                 (not (get navigation direction)))
                   :on-click #(navigate-selected! context direction)}
          label])]
      [:span.toolbar-spacer]
      [toolbar-button
       {:id :refresh
        :class [:quiet (when (or refresh-running? snapshot-running?) :loading)]
        :disabled (or (not bridge-ready?) refresh-running? snapshot-running?)
        :aria-busy (or refresh-running? snapshot-running?)
        :aria-keyshortcuts "R"
        :title "Refresh provenance and source-map argument names (R)"
        :on-click #(refresh-inspector! context)}
       "↻" "Refresh"]
      [toolbar-button
       {:id :component-boxes
        :class :quiet
        :aria-pressed (boolean component-highlights?)
        :aria-keyshortcuts "B"
        :disabled (not bridge-ready?)
        :title (if component-highlights?
                 "Hide Reagent component boxes on the page (B)"
                 "Show Reagent component boxes on the page (B)")
        :on-click #(toggle-component-boxes! context)}
       "◇" "Boxes"]
      [toolbar-button
       {:id :detach
        :class :quiet
        :title detach-title
        :aria-label detach-title
        :on-click on-detach}
       (if floating? "↙" "↗")
       (if floating? "Attach" "Detach")]
      [:button#close
       {:type :button
        :class :quiet
        :title "Close panel (Ctrl+Shift+V)"
        :aria-label "Close panel"
        :on-click on-close}
       "×"]]
     [activity-bar current]
     (when (and has-selection? bridge-ready?)
       [selection-bar context sections graph])
     [:main
      [:section#canvas-wrap
       {:ref #(reset! canvas %)}
       (if (and has-selection? bridge-ready?)
         (into
           [:div#graph
            {:role :region
             :aria-label "re-frame data flow from app-db paths to the selected element"}]
           (map (fn [section]
                  ^{:key (:kind section)} [section-view context section graph])
                sections))
         [empty-view context])]]
     [:footer.status-bar
      [:span {:class [:status-dot (or status-kind :ok)] :aria-hidden true}]
      [:span#status {:role :status :title status-message} status-message]
      [:span.status-hint "Ctrl+Shift+V"]]]))

(defn panel-error-message [error]
  (let [message (or (some-> error .-message)
                    (ex-message error)
                    (when (some? error) (str error)))]
    (if (str/blank? (str message))
      "Unknown inspector rendering error"
      (str message))))

(defn- clear-failed-graph! [{:keys [state]} retry?]
  (let [failed-revision (:revision @state)]
    (swap! state assoc
           :graph nil
           :sections []
           :has-selection? false
           :empty-message select-element-message
           :status-kind :warn
           :status-message (if retry?
                             "Retrying selected element…"
                             "Choose another Reagent element.")
           :failed-revision (when-not retry? failed-revision)
           :revision (if retry? -1 failed-revision))
    (reset-app-db-view-state! state)))

(defn- recover-panel-render! [context ^js boundary retry?]
  (clear-failed-graph! context retry?)
  (.setState boundary #js {:error nil}))

(defn- panel-error-view [context boundary error]
  (let [{:keys [on-close]} context]
    [:div.panel-shell.panel-render-failed
     [:header.toolbar
      [:div.brand
       [:span.brand-mark {:aria-hidden true} "◆"]
       [:strong "re-frame.vertica"]]
      [:span#status "The selected element could not be displayed"]
      [:button#close
       {:type :button
        :class :quiet
        :title "Close panel (Ctrl+Shift+V)"
        :aria-label "Close panel"
        :on-click on-close}
       "×"]]
     [:main
      [:section.panel-render-error
       [:div.panel-render-error-card
        [:div.panel-render-error-mark "!"]
        [:div
         [:h2 "Inspector rendering failed"]
         [:p "The panel stayed open, but one of the selected element's values could not be rendered."]
         [:pre (panel-error-message error)]
         [:div.panel-render-error-actions
          [:button
           {:type :button
            :on-click #(recover-panel-render! context boundary true)}
           "Retry"]
          [:button
           {:type :button
            :on-click (fn [_]
                        (recover-panel-render! context boundary false)
                        (toggle-picker! context))}
           "Choose another element"]]]]]]]))

(def ^:private panel-error-boundary
  (r/create-class
    {:display-name "re-frame.vertica/panel-error-boundary"
     :get-initial-state (fn [_] #js {:error nil})
     :get-derived-state-from-error (fn [error] #js {:error error})
     :component-did-catch
     (fn [_ error info]
       (.error js/console "re-frame.vertica panel rendering failed" error info))
     :render
     (fn [boundary]
       (let [context (second (r/argv boundary))
             error (some-> boundary .-state (.-error))]
         (if error
           [panel-error-view context boundary error]
           [panel-view context])))}))

(defn mount!
  [{:keys [mount-node storage inspected-document inspected-window
           on-close on-detach on-picking-change open-source on-resize-start
           on-resize-key-down on-resize-double-click]
    :or {on-close (fn [])
         on-detach (fn [])
         on-picking-change (fn [_])
         on-resize-start (fn [_])
         on-resize-key-down (fn [_])
         on-resize-double-click (fn [_])}}]
  (let [state (r/atom {:graph nil
                       :sections []
                       :revision -1
                       :collapsed-nodes #{}
                       :collapsed-db-paths #{}
                       :expanded-default-db-paths #{}
                       :collapsed-subscription-levels #{}
                       :known-subscription-levels #{}
                       :subscription-levels-initialized? false
                       :subscription-selection-id nil
                       :db-selection-generation nil
                       :expanded-values {}
                       :expanded-db-values {}
                       :loading-values #{}
                       :loading-db-paths #{}
                       :last-selection nil
                       :source-index {}
                       :argument-name-cache {}
                       :loaded-source-urls #{}
                       :source-resources-ready? false
                       :source-resources-loading nil
                       :selected-source-location nil
                       :poll-timer nil
                       :running? false
                       :bridge-ready? false
                       :connection-running? false
                       :navigation-running? false
                       :refresh-running? false
                       :snapshot-running? false
                       :failed-revision nil
                       :picker-active? false
                       :floating? false
                       :has-selection? false
                       :empty-message select-element-message
                       :status-message "Ready"
                       :status-kind :ok
                       :hover-label nil
                       :collapsed-sections #{}
                       :navigation {}
                       :component-highlights?
                       (component-boxes-preference {:storage storage})
                       :component-associations {}
                       :app-db-association-patterns []
                       :app-db-association-index nil})
        canvas (atom nil)
        context* (atom nil)
        context {:mount-node mount-node
                 :storage storage
                 :inspected-document inspected-document
                 :inspected-window inspected-window
                 :on-picking-change on-picking-change
                 :on-close on-close
                 :on-detach on-detach
                 :on-resize-start on-resize-start
                 :on-resize-key-down on-resize-key-down
                 :on-resize-double-click on-resize-double-click
                 :open-source open-source
                 :canvas canvas
                 :state state
                 :render! (fn [graph options] (render! @context* graph options))}]
    (reset! context* context)
    (rdom/render [panel-error-boundary context] mount-node)
    context))
