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

(defn- call-bridge [method & arguments]
  (bridge/decode
    (case method
      :capabilities (bridge/capabilities)
      :status (bridge/status)
      :snapshot (bridge/snapshot (boolean (first arguments)))
      :stop-analysis (bridge/stop-analysis)
      :navigate-element (bridge/navigate-element (name (first arguments)))
      :start-picker (bridge/start-picker)
      :stop-picker (bridge/stop-picker)
      :set-component-highlights (bridge/set-component-highlights (first arguments))
      :expand-node (bridge/expand-node (first arguments))
      :expand-app-db-path (apply bridge/expand-app-db-path arguments)
      (throw (js/Error. (str "Unknown panel bridge method: " (name method)))))))

(defn- token-hiccup [source]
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
  (swap! state assoc :component-highlights? (boolean enabled?)))

(defn- show-error! [{:keys [state]} error]
  (swap! state assoc :status-message
         (or (.-message error) (ex-message error) (str error))))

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
   (let [leaves (cached-leaf-most-components components (get-in @state [:graph :edges]))]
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
                          :title (str "Reagent component: " (:label component))}
                   (or (:label component) "Anonymous component")])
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
  (let [collapsed? (contains? (:collapsed-nodes @state) (:id node))
        expanded (get (:expanded-values @state) (:id node))
        showing? (= (:token expanded) (:token node))
        loading? (contains? (:loading-values @state) (:id node))
        value-title (if showing?
                      "Double-click to show the preview"
                      "Double-click to show the complete value")]
    [:article {:class [:node-row
                       (:kind node)
                       (when (false? (:complete? node)) :partial)
                       (when collapsed? :collapsed)]
               :title (when (false? (:complete? node))
                        (or (:reason node)
                            "App-db provenance is incomplete for this subscription."))
               :data-node-id (:id node)
               :style {"--depth" (str (min (or (:depth node) 0) 8))}}
     [:div.node-content
      (into
        [:div.identity-cell
         [:div.tree-indent
          [:span.kind-dot]
          (edn-code context :node-identity (:label node))]]
        (when (contains? #{:subscription :prop} (:kind node))
          (when-let [badges (component-badges
                              context (get (:component-associations @state) (:id node)))]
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
     [:button {:type :button
               :class :row-toggle
               :title (if collapsed? "Expand row" "Collapse row")
               :aria-label (if collapsed? "Expand row" "Collapse row")
               :on-click (fn [event]
                           (.stopPropagation event)
                           (swap! state update :collapsed-nodes
                                  toggle-set-member (:id node)))}
      (if collapsed? "+" "−")]]))

(defn- db-node-state [node]
  (cond
    (= :ellipsis (:kind node)) :ellipsis
    (:exact? node) :exact
    (:touched? node) :ancestor
    :else :context))

(defn- db-collection? [node]
  (contains? #{:map :vector :set} (:kind node)))

(defn- db-node-collapsed? [state node path]
  (or (contains? (:collapsed-db-paths state) path)
      (and (layout/db-collection-starts-collapsed? node)
           (not (contains? (:expanded-default-db-paths state) path)))))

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
        full-value (get (:expanded-db-values @state) path)
        showing? (some? full-value)
        loading? (contains? (:loading-db-paths @state) path)]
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
                          context (components-for-db-node context node) true)]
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
         collapsed? (and collection? (db-node-collapsed? @state node path))
         default-collapsed? (and collection? (layout/db-collection-starts-collapsed? node))
         full-value (get (:expanded-db-values @state) path)
         showing? (some? full-value)
         loading? (contains? (:loading-db-paths @state) path)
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
                   "…")])]
             (when-let [badges (component-badges
                                 context (components-for-db-node context node))]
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

(defn- app-db-section [context section app-db-tree analysis]
  [:section {:class [:graph-section (:kind section) :db-tree-section]}
   [:header.section-header
    [:h2.section-title
     (:title section)
     [:span.section-count (count (:nodes section))]
     (when (:running? analysis)
       [:span.section-progress
        {:title "Candidate app-db paths are verified in the background; confirmed paths appear as they are found."}
        (str "verifying " (:done analysis) "/" (:total analysis))])]]
   (when (and (seq (:nodes section)) app-db-tree)
     [:div.db-tree [db-node-view context app-db-tree]])])

(defn- section-view [{:keys [state] :as context} section graph]
  (if (= :app-db-path (:kind section))
    [app-db-section context section (:app-db-tree graph) (:analysis graph)]
    (let [collapsed-levels (when (:levels section)
                             (:collapsed-subscription-levels @state))]
      [:section {:class [:graph-section
                         (:kind section)
                         (if (:value section) :has-values :single-column)]}
       [:header.section-header
        [:h2.section-title
         (:title section)
         [:span.section-count (count (:nodes section))]]]
       (when (seq (:nodes section))
         [:div.column-headings
          [:span.identity-heading (:identity section)]
          (when (:value section)
            [:span.value-heading (:value section)])])
       (when (seq (:nodes section))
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
                     [:span.level-count (count nodes)]]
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
  (swap! state assoc :navigation (or navigation {})))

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
     (let [warnings (:warnings next-graph)
           {:keys [running? done total]} (:analysis next-graph)]
       (swap! state assoc :status-message
              (cond
                (seq warnings) (str/join " · " (map :message warnings))
                running? (str "Verifying app-db paths " done "/" total " · "
                              (count nodes) " nodes")
                :else (str "Connected · " (count nodes) " nodes"))))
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
  (when (seq message) (swap! state assoc :status-message message))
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
            (swap! state assoc :picker-active? (boolean (:picker-active status)))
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
  (swap! state assoc :status-message message))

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
  [[:parent "↑" "Select parent element"]
   [:child "↓" "Select first child element"]
   [:previous "←" "Select previous sibling"]
   [:next "→" "Select next sibling"]])

(defn- panel-view
  [{:keys [state canvas on-close on-detach on-resize-start on-resize-key-down
           on-resize-double-click]
    :as context}]
  (let [{:keys [bridge-ready? component-highlights? empty-message floating? graph
                has-selection? navigation navigation-running? picker-active?
                refresh-running? sections selected-source-location snapshot-running?
                status-message]}
        @state
        source-title (when selected-source-location
                       (str "Open " (:component-name selected-source-location)
                            " at " (:url selected-source-location)
                            ":" (:line selected-source-location)
                            ":" (:column selected-source-location)))
        detach-title (if floating?
                       "Attach the panel to the application"
                       "Detach the panel into a floating window")]
    [:div {:class [:panel-shell (when-not bridge-ready? :preload-missing)]}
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
     [:header
      [:strong "re-frame.vertica"]
      [:span#status status-message]
      [:div#tree-nav {:role :group :aria-label "Navigate selected DOM element"}
       (for [[direction label title] navigation-controls]
         ^{:key direction}
         [:button {:type :button
                   :data-direction direction
                   :title title
                   :aria-label title
                   :disabled (or (not bridge-ready?)
                                 snapshot-running?
                                 navigation-running?
                                 (not (get navigation direction)))
                   :on-click #(navigate-selected! context direction)}
          label])]
      [:button#open-source
       {:type :button
        :hidden (nil? selected-source-location)
        :title source-title
        :aria-label source-title
        :on-click #(open-selected-source! context)}
       (when selected-source-location
         (str "↗ " (source-basename (:url selected-source-location))
              ":" (:line selected-source-location)))]
      [:button#refresh
       {:type :button
        :class (when (or refresh-running? snapshot-running?) :loading)
        :disabled (or (not bridge-ready?) refresh-running? snapshot-running?)
        :aria-busy (or refresh-running? snapshot-running?)
        :title "Refresh provenance and source-map argument names"
        :on-click #(refresh-inspector! context)}
       "↻ Refresh"]
      [:button#component-boxes
       {:type :button
        :aria-pressed component-highlights?
        :disabled (not bridge-ready?)
        :title (if component-highlights?
                 "Hide Reagent component boxes"
                 "Show Reagent component boxes")
        :on-click #(toggle-component-boxes! context)}
       "◇ Boxes"]
      [:button#choose
       {:type :button
        :data-active picker-active?
        :disabled (or (not bridge-ready?) snapshot-running?)
        :title "Choose an element in the page"
        :on-click #(toggle-picker! context)}
       (if picker-active? "× Cancel" "⌖ Choose")]
      [:button#detach
       {:type :button
        :title detach-title
        :aria-label detach-title
        :on-click on-detach}
       (if floating? "↙ Attach" "↗ Detach")]
      [:button#close
       {:type :button
        :title "Close panel (Ctrl+Shift+V)"
        :aria-label "Close panel"
        :on-click on-close}
       "×"]]
     [:main
      [:section#canvas-wrap
       {:ref #(reset! canvas %)}
       (into
         [:div#graph
          {:role :region
           :aria-label "re-frame data flow from app-db paths to the selected element"}]
         (map (fn [section]
                ^{:key (:kind section)} [section-view context section graph])
              sections))
       [:div#empty {:hidden has-selection?} empty-message]]]]))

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
     [:header
      [:strong "re-frame.vertica"]
      [:span#status "The selected element could not be displayed"]
      [:button#close
       {:type :button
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
