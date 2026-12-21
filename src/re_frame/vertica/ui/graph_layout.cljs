(ns re-frame.vertica.ui.graph-layout
  (:require [re-frame.vertica.shared :as shared]))

(def section-order [:app-db-path :subscription :prop :component :element])

(def section-meta
  {:app-db-path {:title "APP-DB" :short "app-db" :identity "PATH" :value "VALUE"
                 :hint "Paths whose change alters the selected element"
                 :empty "No contributing app-db paths"}
   :subscription {:title "SUBSCRIPTIONS" :short "subs" :identity "QUERY" :value "VALUE"
                  :hint "Level 0 is read by the component; deeper levels feed it"
                  :empty "The component reads no subscriptions"}
   :prop {:title "PROPS" :short "props" :identity "ARGUMENT" :value "VALUE"
          :hint "Arguments passed to the leaf component"
          :empty "The component takes no arguments"}
   :component {:title "REAGENT COMPONENTS" :short "components" :identity "COMPONENT"
               :hint "Render owners, innermost first"
               :empty "No owning Reagent component"}
   :element {:title "SELECTED ELEMENT" :short "element" :identity "ELEMENT"
             :hint "The DOM element being inspected"
             :empty "No element"}})

(defn compare-nodes [a b]
  (let [label-order (compare (str (:label a)) (str (:label b)))]
    (if (zero? label-order)
      (compare (str (:id a)) (str (:id b)))
      label-order)))

(defn- compare-paths [a b]
  (let [specificity-order (compare (or (:specificity b) 0)
                                   (or (:specificity a) 0))]
    (if (zero? specificity-order) (compare-nodes a b) specificity-order)))

(defn group-db-vector-entries [entries]
  (reduce (fn [groups entry]
            (let [layout (if (= :scalar (get-in entry [:node :kind])) :compact :tree)]
              (if (= layout (:layout (peek groups)))
                (update-in groups [(dec (count groups)) :entries] conj entry)
                (conj groups {:layout layout :entries [entry]}))))
          []
          (or entries [])))

(defn db-collection-starts-collapsed?
  ([node] (db-collection-starts-collapsed? node 5))
  ([node threshold]
   (and (contains? #{:map :vector :set} (:kind node))
        (true? (:all-children? node))
        (> (or (:child-count node) 0) threshold))))

(defn app-db-path-matches? [actual pattern]
  (and (vector? actual)
       (vector? pattern)
       (= (count actual) (count pattern))
       (every? true?
               (map (fn [actual-segment pattern-segment]
                      (or (= shared/association-wildcard pattern-segment)
                          (= (str actual-segment) (str pattern-segment))))
                    actual pattern))))

(defn- assign-depths [nodes children initial-queue]
  (let [by-id (into {} (map (juxt :id identity)) nodes)
        sorted-nodes (sort compare-nodes nodes)]
    (loop [queue (vec initial-queue)
           index 0
           depths {}]
      (if (< index (count queue))
        (let [[id depth] (nth queue index)
              current (get depths id)]
          (if (and (some? current) (<= current depth))
            (recur queue (inc index) depths)
            (let [next-nodes (->> (get children id [])
                                  (keep by-id)
                                  (sort compare-nodes))]
              (recur (into queue (map #(vector (:id %) (inc depth))) next-nodes)
                     (inc index)
                     (assoc depths id depth)))))
        (if-let [unvisited (first (remove #(contains? depths (:id %)) sorted-nodes))]
          (recur (conj queue [(:id unvisited) 0]) index depths)
          depths)))))

(defn- hierarchical-nodes [nodes edges reverse-flow?]
  (if (< (count nodes) 2)
    (mapv #(assoc % :depth 0) nodes)
    (let [ids (set (map :id nodes))
          initial (zipmap ids (repeat []))
          {:keys [children incoming]}
          (reduce (fn [{:keys [children incoming] :as state} edge]
                    (let [from (:from edge)
                          to (:to edge)]
                      (if (or (not (contains? ids from))
                              (not (contains? ids to))
                              (= from to))
                        state
                        (let [parent (if reverse-flow? to from)
                              child (if reverse-flow? from to)]
                          {:children (update children parent conj child)
                           :incoming (update incoming child inc)}))))
                  {:children initial :incoming (zipmap ids (repeat 0))}
                  edges)
          roots (sort compare-nodes (filter #(zero? (get incoming (:id %))) nodes))
          depths (assign-depths nodes children (map #(vector (:id %) 0) roots))]
      (->> nodes
           (map #(assoc % :depth (get depths (:id %) 0)))
           (sort (fn [a b]
                   (let [depth-order (compare (:depth a) (:depth b))]
                     (if (zero? depth-order) (compare-nodes a b) depth-order))))
           vec))))

(defn- group-levels [nodes]
  (->> nodes
       (group-by :depth)
       (sort-by key)
       (mapv (fn [[level level-nodes]] {:level level :nodes level-nodes}))))

(defn build-component-associations
  "node id -> the components (innermost first) whose rendering it feeds, for
  every node upstream of a component's direct render inputs."
  [nodes edges]
  (let [by-id (into {} (map (juxt :id identity)) nodes)
        components (filterv #(= :component (:kind %)) nodes)
        ;; JS maps of arrays: built in one pass, no atom swaps per edge.
        upstream (js/Map.)
        direct-inputs (js/Map.)
        push! (fn [^js m k v]
                (if-let [items (.get m k)]
                  (.push items v)
                  (.set m k #js [v])))
        component-children (atom (zipmap (map :id components) (repeat [])))]
    (doseq [edge edges
            :when (and (contains? by-id (:from edge))
                       (contains? by-id (:to edge)))]
      (case (:kind edge)
        :data-input (push! upstream (:to edge) (:from edge))
        :render-input (when (= :component (:kind (get by-id (:to edge))))
                        (push! direct-inputs (:to edge) (:from edge)))
        :render-ownership (when (and (= :component (:kind (get by-id (:from edge))))
                                     (= :component (:kind (get by-id (:to edge)))))
                            (swap! component-children update (:from edge) conj (:to edge)))
        nil))
    (let [leaf-ranks (atom {})]
      (letfn [(leaf-rank [id visiting]
                (if-let [rank (get @leaf-ranks id)]
                  rank
                  (if (contains? visiting id)
                    0
                    (let [children (get @component-children id [])
                          rank (if (seq children)
                                 (inc (apply max (map #(leaf-rank % (conj visiting id)) children)))
                                 0)]
                      (swap! leaf-ranks assoc id rank)
                      rank))))]
        (doseq [id (keys @component-children)] (leaf-rank id #{}))
        (let [;; id -> array of the component ids it feeds
              fed (js/Map.)]
          (doseq [component components
                  :let [component-id (:id component)
                        queue (.slice (or (.get direct-inputs component-id) #js []))
                        visited (js/Set.)]]
            (loop [index 0]
              (when (< index (.-length queue))
                (let [id (aget queue index)]
                  (when-not (.has visited id)
                    (.add visited id)
                    (push! fed id component-id)
                    (when-let [inputs (.get upstream id)]
                      (.forEach inputs #(.push queue %))))
                  (recur (inc index))))))
          ;; Most nodes feed the same components; sort each distinct set once
          ;; and share the resulting vector.
          (let [sorted-by-set (js/Map.)
                rank-order (fn [a b]
                             (let [order (compare (get @leaf-ranks (:id a) 0)
                                                  (get @leaf-ranks (:id b) 0))]
                               (if (zero? order) (compare-nodes a b) order)))
                result (volatile! (transient {}))]
            (.forEach fed
                      (fn [component-ids id]
                        (let [set-key (.join (.sort (.slice component-ids)) "\u0000")
                              sorted (or (.get sorted-by-set set-key)
                                         (let [sorted (->> component-ids
                                                           (keep by-id)
                                                           (sort rank-order)
                                                           vec)]
                                           (.set sorted-by-set set-key sorted)
                                           sorted))]
                          (vswap! result assoc! id sorted))))
            (persistent! @result)))))))

(defn leaf-most-components [components edges]
  (let [by-id (into {} (map (juxt :id identity)) components)
        children (reduce (fn [result edge]
                           (if (= :render-ownership (:kind edge))
                             (update result (:from edge) (fnil conj []) (:to edge))
                             result))
                         {}
                         edges)
        associated-descendant?
        (fn [id]
          (loop [queue (vec (get children id [])) index 0 visited #{}]
            (if (< index (count queue))
              (let [child-id (nth queue index)]
                (cond
                  (contains? visited child-id) (recur queue (inc index) visited)
                  (contains? by-id child-id) true
                  :else (recur (into queue (get children child-id []))
                               (inc index)
                               (conj visited child-id))))
              false)))]
    (->> (vals by-id)
         (remove #(associated-descendant? (:id %)))
         (sort compare-nodes)
         vec)))

(defn build-sections
  ([nodes] (build-sections nodes []))
  ([nodes edges]
   (let [layers (group-by :kind nodes)
         kind-by-id (into {} (map (juxt :id :kind)) nodes)]
     (mapv
       (fn [kind]
         (let [path-layer? (= :app-db-path kind)
               layer (vec (sort (if path-layer? compare-paths compare-nodes)
                                (get layers kind [])))
               same-kind-edges (filterv #(and (= kind (get kind-by-id (:from %)))
                                              (= kind (get kind-by-id (:to %))))
                                        edges)
               ordered (if path-layer?
                         (mapv #(assoc % :depth 0) layer)
                         (hierarchical-nodes layer same-kind-edges
                                             (contains? #{:subscription :component} kind)))]
           (merge {:kind kind
                   :nodes ordered
                   :levels (when (= :subscription kind) (group-levels ordered))}
                  (get section-meta kind))))
       section-order))))
