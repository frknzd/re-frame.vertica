(ns re-frame.vertica.tracker
  (:require [re-frame.vertica.shared :as shared]))

(declare tracked-node)

(deftype ^:private TrieNode
  [parent segment
   ^:mutable read?
   ^:mutable structural?
   ^:mutable completed?
   ^:mutable kw-children
   ^:mutable prim-children
   ^:mutable other-children])

(defn- make-node [parent segment]
  (TrieNode. parent segment false false false nil nil nil))

(defn read-log []
  (make-node nil nil))

(defn- node-path [^TrieNode node]
  (loop [cur node acc ()]
    (if (.-parent cur)
      (recur (.-parent cur) (conj acc (.-segment cur)))
      (vec acc))))

(defn- child-node! [^TrieNode node k]
  (cond
    (keyword? k)
    (let [fqn (.-fqn k)
          m (or (.-kw-children node)
                (let [m (js/Map.)]
                  (set! (.-kw-children node) m)
                  m))]
      (or (.get m fqn)
          (let [c (make-node node k)]
            (.set m fqn c)
            c)))

    (or (string? k) (number? k) (boolean? k) (nil? k))
    (let [m (or (.-prim-children node)
                (let [m (js/Map.)]
                  (set! (.-prim-children node) m)
                  m))]
      (or (.get m k)
          (let [c (make-node node k)]
            (.set m k c)
            c)))

    :else
    (let [m (or (.-other-children node) {})]
      (if-let [existing (get m k)]
        existing
        (let [c (make-node node k)]
          (set! (.-other-children node) (assoc m k c))
          c)))))

(defn- navigate! [^TrieNode root path]
  (reduce child-node! root path))

(defn- record-child! [^TrieNode node k]
  (let [^TrieNode c (child-node! node k)]
    (set! (.-read? c) true)
    c))

(defn- record-structural! [^TrieNode node]
  (set! (.-structural? node) true))

(defn- complete-iteration! [^TrieNode node]
  (set! (.-completed? node) true))

(defn- collect-paths! [^TrieNode node path out]
  (let [child-read? (volatile! false)
        visit! (fn [^TrieNode c]
                 (when (collect-paths! c (conj path (.-segment c)) out)
                   (vreset! child-read? true)))]
    (when-let [m (.-kw-children node)]
      (.forEach m (fn [c _] (visit! c))))
    (when-let [m (.-prim-children node)]
      (.forEach m (fn [c _] (visit! c))))
    (when-let [m (.-other-children node)]
      (doseq [[_ c] m] (visit! c)))
    (let [has-read-desc? @child-read?
          r? (.-read? node)]
      (cond
        (and r? (not has-read-desc?))
        (.push out path)

        (and (.-structural? node)
             (not (and (.-completed? node) has-read-desc?)))
        (.push out path))
      (or r? has-read-desc?))))

(defn recorded-paths [^TrieNode root]
  (let [out #js []]
    (collect-paths! root [] out)
    (shared/sort-by-key pr-str (array-seq out))))

(defn- unsupported! [op ^TrieNode node]
  (throw (ex-info (str "unsupported replay operation: " (name op))
                  {:type ::unsupported :operation op :path (node-path node)})))

(defn- child [^TrieNode node key value]
  (tracked-node (record-child! node key) value))

(defn- unchunked-seq
  "Transform collection entries one at a time. Core map/map-indexed may realize
  a whole chunk, which would over-report paths after first/take/some stops."
  [items transform on-complete]
  (lazy-seq
    (if-let [items (seq items)]
      (cons (transform (first items))
            (unchunked-seq (next items) transform on-complete))
      (do (on-complete) nil))))

(defn- unchunked-indexed-seq [items index transform on-complete]
  (lazy-seq
    (if-let [items (seq items)]
      (cons (transform index (first items))
            (unchunked-indexed-seq (next items) (inc index) transform on-complete))
      (do (on-complete) nil))))

(defn- unchunked-vec-seq [^TrieNode node value index n]
  (lazy-seq
    (if (< index n)
      (cons (child node index (nth value index))
            (unchunked-vec-seq node value (inc index) n))
      (do (complete-iteration! node) nil))))

(defn- collection-seq [^TrieNode node value]
  (record-structural! node)
  (let [on-complete #(complete-iteration! node)]
    (cond
      (map? value)
      ;; Real map entries, so `key`, `val`, `keys`, and `vals` work.
      (seq (unchunked-seq value
              (fn [[k v]] (MapEntry. k (child node k v) nil)) on-complete))

      (vector? value)
      (let [n (count value)]
        (if (pos? n)
          (unchunked-vec-seq node value 0 n)
          (do (complete-iteration! node) nil)))

      (set? value)
      (seq (unchunked-seq value
              (fn [item] (child node item item)) on-complete))

      (sequential? value)
      (seq (unchunked-indexed-seq value 0
              (fn [index item] (child node index item)) on-complete))

      :else (seq value))))

(defn- collection-count [^TrieNode node value]
  ;; Count depends on collection structure, not on every current member.
  (record-structural! node)
  (count value))

(defn- tracked-kv-reduce [^TrieNode node value f init]
  (record-structural! node)
  (if (empty? value)
    (do (complete-iteration! node) init)
    (let [short-circuited? (volatile! false)
          result (reduce-kv (fn [acc k v]
                              (let [next (f acc k (child node k v))]
                                (when (reduced? next) (vreset! short-circuited? true))
                                next))
                            init value)]
      (when-not @short-circuited? (complete-iteration! node))
      result)))

(defn- tracked-vec-reduce
  ([^TrieNode node value f]
   (record-structural! node)
   (let [n (count value)]
     (cond
       (zero? n) (do (complete-iteration! node) (f))
       (= 1 n) (let [v (child node 0 (nth value 0))]
                 (complete-iteration! node)
                 v)
       :else
       (loop [i 1
              acc (child node 0 (nth value 0))]
         (if (< i n)
           (let [next (f acc (child node i (nth value i)))]
             (if (reduced? next)
               @next
               (recur (inc i) next)))
           (do (complete-iteration! node) acc))))))
  ([^TrieNode node value f start]
   (record-structural! node)
   (let [n (count value)]
     (loop [i 0
            acc start]
       (if (< i n)
         (let [next (f acc (child node i (nth value i)))]
           (if (reduced? next)
             @next
             (recur (inc i) next)))
         (do (complete-iteration! node) acc))))))

(defn- tracked-map-reduce
  ([^TrieNode node value f]
   (record-structural! node)
   (if-let [s (seq value)]
     (let [e0 (first s)
           init (MapEntry. (key e0) (child node (key e0) (val e0)) nil)]
       (loop [s (next s) acc init]
         (if s
           (let [e (first s)
                 next-acc (f acc (MapEntry. (key e) (child node (key e) (val e)) nil))]
             (if (reduced? next-acc)
               @next-acc
               (recur (next s) next-acc)))
           (do (complete-iteration! node) acc))))
     (do (complete-iteration! node) (f))))
  ([^TrieNode node value f start]
   (record-structural! node)
   (let [short-circuited? (volatile! false)
         result (reduce-kv (fn [acc k v]
                             (let [next-acc (f acc (MapEntry. k (child node k v) nil))]
                               (when (reduced? next-acc) (vreset! short-circuited? true))
                               next-acc))
                           start value)]
     (when-not @short-circuited? (complete-iteration! node))
     result)))

(deftype TrackedMap [value ^TrieNode node]
  ILookup
  (-lookup [_ k]
    (if (contains? value k)
      (child node k (get value k))
      (do (record-child! node k) nil)))
  (-lookup [_ k not-found]
    (if (contains? value k)
      (child node k (get value k))
      (do (record-child! node k) not-found)))
  IAssociative
  (-contains-key? [_ k] (record-child! node k) (contains? value k))
  (-assoc [_ _ _] (unsupported! :assoc node))
  IMap
  (-dissoc [_ _] (unsupported! :dissoc node))
  ICounted
  (-count [_] (collection-count node value))
  ISeqable
  (-seq [_] (collection-seq node value))
  IReduce
  (-reduce [_ f] (tracked-map-reduce node value f))
  (-reduce [_ f start] (tracked-map-reduce node value f start))
  IKVReduce
  (-kv-reduce [_ f init]
    (tracked-kv-reduce node value f init))
  ICollection
  (-conj [_ _] (unsupported! :conj node))
  IEmptyableCollection
  (-empty [_] {})
  IEquiv
  (-equiv [_ other] (= value other))
  IPrintWithWriter
  (-pr-writer [_ writer _] (-write writer (str "#<tracked " (pr-str value) ">"))))

(deftype TrackedVector [value ^TrieNode node]
  ILookup
  (-lookup [_ k] (if (and (integer? k) (< -1 k (count value)))
                   (child node k (nth value k))
                   (do (record-child! node k) nil)))
  (-lookup [_ k not-found] (if (and (integer? k) (< -1 k (count value)))
                             (child node k (nth value k))
                             (do (record-child! node k) not-found)))
  IIndexed
  (-nth [_ n]
    (let [c (record-child! node n)]
      (tracked-node c (nth value n))))
  (-nth [_ n not-found] (if (< -1 n (count value))
                          (child node n (nth value n))
                          (do (record-child! node n) not-found)))
  IAssociative
  (-contains-key? [_ k] (record-child! node k) (and (integer? k) (< -1 k (count value))))
  (-assoc [_ _ _] (unsupported! :assoc node))
  IVector
  (-assoc-n [_ _ _] (unsupported! :assoc-n node))
  ISequential
  ICounted
  (-count [_] (collection-count node value))
  ISeqable
  (-seq [_] (collection-seq node value))
  IReduce
  (-reduce [_ f] (tracked-vec-reduce node value f))
  (-reduce [_ f start] (tracked-vec-reduce node value f start))
  IKVReduce
  (-kv-reduce [_ f init]
    (tracked-kv-reduce node value f init))
  ICollection
  (-conj [_ _] (unsupported! :conj node))
  IEmptyableCollection
  (-empty [_] [])
  IStack
  (-peek [_] (when (seq value) (child node (dec (count value)) (peek value))))
  (-pop [_] (unsupported! :pop node))
  IEquiv
  (-equiv [_ other] (= value other))
  IPrintWithWriter
  (-pr-writer [_ writer _] (-write writer (str "#<tracked " (pr-str value) ">"))))

(deftype TrackedSet [value ^TrieNode node]
  ILookup
  (-lookup [_ k] (record-child! node k) (get value k))
  (-lookup [_ k not-found] (record-child! node k) (get value k not-found))
  ISet
  (-disjoin [_ _] (unsupported! :disjoin node))
  IFn
  (-invoke [_ k] (record-child! node k) (get value k))
  (-invoke [_ k not-found] (record-child! node k) (get value k not-found))
  ICounted
  (-count [_] (collection-count node value))
  ISeqable
  (-seq [_] (collection-seq node value))
  IReduce
  (-reduce [this f] (reduce f (seq this)))
  (-reduce [this f start] (reduce f start (seq this)))
  ICollection
  (-conj [_ _] (unsupported! :conj node))
  IEmptyableCollection
  (-empty [_] #{})
  IEquiv
  (-equiv [_ other] (= value other))
  IPrintWithWriter
  (-pr-writer [_ writer _] (-write writer (str "#<tracked " (pr-str value) ">"))))

(deftype TrackedSequential [value ^TrieNode node]
  ISequential
  ICounted
  (-count [_] (collection-count node value))
  ISeqable
  (-seq [_] (collection-seq node value))
  IReduce
  (-reduce [this f] (reduce f (seq this)))
  (-reduce [this f start] (reduce f start (seq this)))
  ICollection
  (-conj [_ _] (unsupported! :conj node))
  IEmptyableCollection
  (-empty [_] '())
  IEquiv
  (-equiv [_ other] (= value other))
  IPrintWithWriter
  (-pr-writer [_ writer _] (-write writer (str "#<tracked " (pr-str value) ">"))))

(defn- tracked-node [^TrieNode node value]
  (cond
    (map? value) (TrackedMap. value node)
    (vector? value) (TrackedVector. value node)
    (set? value) (TrackedSet. value node)
    (sequential? value) (TrackedSequential. value node)
    :else value))

(defn tracked [reads path value]
  (tracked-node (navigate! reads path) value))

(defn replay
  "Replay a pure layer-2 computation against read-tracking collections. Returns
  all proven paths even when the computation throws."
  [computation app-db query-v dyn-v]
  (let [reads (read-log)]
    (try
      (if (some? dyn-v)
        (computation (tracked-node reads app-db) query-v dyn-v)
        (computation (tracked-node reads app-db) query-v))
      {:paths (recorded-paths reads) :complete? true}
      (catch :default error
        {:paths (recorded-paths reads)
         :complete? false
         :reason (or (ex-message error) (str error))
         :operation (:operation (ex-data error))}))))
