(ns re-frame.vertica.causal
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [re-frame.vertica.react :as react]
            [re-frame.vertica.shared :as shared]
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
            (do
              (.add seen before)
              (.set replacements before after)
              (recur
                (cond
                  (and (map? before) (map? after))
                  (reduce-kv (fn [result k child]
                               (if (contains? after k)
                                 (conj result [child (get after k)])
                                 result))
                             stack before)

                  (and (vector? before) (vector? after))
                  (let [n (min (count before) (count after))]
                    (loop [i 0 result stack]
                      (if (< i n)
                        (recur (inc i) (conj result [(nth before i) (nth after i)]))
                        result)))

                  (and (array? before) (array? after))
                  (let [n (min (alength before) (alength after))]
                    (loop [i 0 result stack]
                      (if (< i n)
                        (recur (inc i) (conj result [(aget before i) (aget after i)]))
                        result)))

                  :else
                  (let [after-by-key (into {} (children after))]
                    (reduce (fn [result [key child]]
                              (if (contains? after-by-key key)
                                (conj result [child (get after-by-key key)])
                                result))
                            stack (children before))))))))))))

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
  (and (str/starts-with? key "on")
       (boolean (re-find #"^on(?:-|[A-Z])" key))))

(declare normalize-visible-value)

(defn- visible-attribute-key
  "The string key under which an attribute is visible, or nil when hidden."
  [raw-key value]
  (when-not (fn? value)
    (let [key (if (keyword? raw-key) (name raw-key) (str raw-key))]
      (case key
        ("children" "key" "ref") nil
        (when-not (event-attribute? key) key)))))

(defn- reduce-visible-attributes
  "Reduce f over [acc key raw-value] for each visible attribute; honors `reduced`."
  [f acc attributes]
  (let [step (fn [acc raw-key value]
               (if-let [key (visible-attribute-key raw-key value)]
                 (f acc key value)
                 acc))]
    (cond
      (map? attributes) (reduce-kv step acc attributes)
      (and attributes (object? attributes))
      (let [keys (js/Object.keys attributes)
            n (alength keys)]
        (loop [i 0 acc acc]
          (if (or (>= i n) (reduced? acc))
            (unreduced acc)
            (let [k (aget keys i)]
              (recur (inc i) (step acc k (gobj/get attributes k)))))))
      :else acc)))

(defn- visible-attributes [attributes]
  (reduce-visible-attributes
    (fn [result key value] (assoc result key (normalize-visible-value value)))
    (sorted-map) attributes))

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
     (set? value) (->> value (map #(normalize-visible-value % seen)) (shared/sort-by-key pr-str))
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
                          :classes (vec classes)
                          :class (when (seq classes) (str/join " " classes))}]
          (.set hiccup-tag-cache raw descriptor)
          descriptor))))

;; Hiccup vector heads, classified once with a string switch instead of
;; repeated keyword comparisons.
(def ^:private head-element 0)
(def ^:private head-fragment 1)
(def ^:private head-interop 2)
(def ^:private head-component 3)
(def ^:private head-other 4)

(defn- head-kind [head]
  (cond
    (keyword? head) (case (.-fqn ^js head)
                      "<>" head-fragment
                      (">" "f>" "r>") head-interop
                      head-element)
    (string? head) head-element
    (fn? head) head-component
    :else head-other))

(defonce ^:private tag-parts-cache (js/Map.))

(defn- hiccup-tag-parts
  "The hiccup-tag descriptor as #js [tag id class] for hot loops."
  [tag]
  (let [raw (name tag)]
    (or (.get tag-parts-cache raw)
        (let [{:keys [tag id class]} (hiccup-tag tag)
              parts #js [tag id class]]
          (.set tag-parts-cache raw parts)
          parts))))

(defn- react-element? [value]
  (and value (object? value) (some? (gobj/get value "props"))
       (some? (gobj/get value "type"))))

;; A host element whose attributes and children have not been normalized yet.
;; Branch selection only needs the element positions along one route, so the
;; rest of a (possibly very large) render output is never normalized.
(deftype ^:private PendingElement [source form])

(defn- pending-element? [node]
  (instance? PendingElement node))

;; Nested component elements are not rendered: a selected node inside one has a
;; nearer Reagent owner and is analyzed there. Their visible arguments (Reagent
;; argv, other props) still identify what they show, so a reordered or
;; re-parameterized child is a visible change.
(defn- react-component-node [element]
  (let [type (gobj/get element "type")]
    {:kind :opaque-component
     :name (or (gobj/get type "displayName") (gobj/get type "name") "component")
     :props (visible-attributes (gobj/get element "props"))}))

(defn- hiccup-component-name [form]
  (let [head (nth form 0)]
    (or (gobj/get head "displayName") (gobj/get head "name") "component")))

(defn- interop-component-name [form]
  (let [component (nth form 1 nil)]
    (or (some-> component (gobj/get "displayName"))
        (some-> component (gobj/get "name"))
        "component")))

(defn- interop-component-node [form]
  {:kind :opaque-component
   :name (interop-component-name form)
   :props {"argv" (normalize-visible-value (vec (drop 2 form)))}})

(defn- hiccup-component-node [form]
  {:kind :opaque-component
   :name (hiccup-component-name form)
   :props {"argv" (normalize-visible-value (vec (rest form)))}})

(declare walk-nodes)

(defn- walk-each [rf acc xs]
  (loop [acc acc
         s (seq xs)]
    (if (or (nil? s) (reduced? acc))
      acc
      (recur (walk-nodes rf acc (first s)) (next s)))))

(defn- walk-nodes
  "Reduce rf over the visible nodes of value, in order. Host elements stay
  pending; text and opaque component nodes are final. When rf returns a
  `reduced` value the walk stops and returns it still wrapped, so callers can
  stop without visiting (or realizing) later siblings."
  [rf acc value]
  (cond
    (nil? value) acc

    (react-element? value)
    (let [type (gobj/get value "type")]
      (cond
        (string? type) (rf acc (PendingElement. :react value))
        ;; A Fragment has no host representation; its visible children occupy
        ;; the surrounding level directly.
        (= "symbol" (js* "typeof ~{}" type))
        (walk-nodes rf acc (gobj/get (gobj/get value "props") "children"))
        :else (rf acc (react-component-node value))))

    (vector? value)
    (let [kind (head-kind (nth value 0 nil))]
      (cond
        ;; Reagent Hiccup special forms.
        (== kind head-fragment)
        (walk-each rf acc (drop (if (map? (nth value 1 nil)) 2 1) value))
        (== kind head-interop) (rf acc (interop-component-node value))
        (== kind head-element) (rf acc (PendingElement. :hiccup value))
        ;; Raw Hiccup component vector, e.g. [row-view id].
        (== kind head-component) (rf acc (hiccup-component-node value))
        :else (walk-each rf acc value)))

    (array? value) (walk-each rf acc (array-seq value))
    (and (sequential? value) (not (string? value))) (walk-each rf acc value)
    (or (string? value) (number? value) (keyword? value) (symbol? value))
    (rf acc {:kind :text :text (str value)})
    :else acc))

(defn- flat-nodes [value]
  (persistent! (walk-nodes conj! (transient []) value)))

(defn- element-parts
  "Tag, raw (unnormalized) attributes, and raw children of a pending host
  element, as a JS array."
  [^PendingElement node]
  (let [form (.-form node)]
    (if (keyword-identical? :react (.-source node))
      (let [props (gobj/get form "props")]
        #js [(gobj/get form "type") props (gobj/get props "children")])
      (let [descriptor (hiccup-tag (nth form 0))
            second-value (nth form 1 nil)
            attributes (if (map? second-value) second-value {})
            child-start (if (map? second-value) 2 1)
            attributes (cond-> attributes
                         (and (:id descriptor) (not (contains? attributes :id)))
                         (assoc :id (:id descriptor))
                         (and (:class descriptor)
                              (not (or (contains? attributes :class)
                                       (contains? attributes :className))))
                         (assoc :class (:class descriptor)))]
        ;; A seq, not a vector: a child list is never itself a Hiccup form.
        #js [(:tag descriptor) attributes (seq (subvec form (min child-start (count form))))]))))

(defn- shallow-element
  "Tag, visible attributes, and raw children of a pending host element."
  [node]
  (let [parts (element-parts node)]
    {:tag (aget parts 0)
     :attrs (visible-attributes (aget parts 1))
     :raw-children (aget parts 2)}))

(defn- raw-children [^PendingElement node]
  (let [form (.-form node)]
    (if (keyword-identical? :react (.-source node))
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

;; ---------------------------------------------------------------------------
;; Baseline tape
;;
;; Every counterfactual render is compared with the baseline branch. The
;; baseline is compiled once into a flat preorder array (a "tape"), and the raw
;; counterfactual Hiccup / React output is matched against it with an integer
;; cursor. Equivalent to (= baseline (realize-node node)) but without building
;; normalized nodes, allocating per element, or looking up keyword maps, and it
;; stops at the first difference.
;;
;; Entries:
;;   element  [op-element tag key->slot (Map) slot-values (array) attrs end]
;;            followed by its children; `end` is the tape index after them.
;;   text     [op-text string]
;;   component [op-component name argv]   ; a Hiccup component vector or
;;            interop form, shown by its name and normalized arguments
;;   other    [op-other node]       ; compared with `=`

(def ^:private op-element 0)
(def ^:private op-text 1)
(def ^:private op-other 2)
(def ^:private op-component 3)

(defn- compile-tape! [^js tape node]
  (cond
    (and (map? node) (keyword-identical? :element (:kind node)) (== 4 (count node))
         (map? (:attrs node)) (vector? (:children node)))
    (let [attrs (:attrs node)
          index (js/Map.)
          values #js []
          pos (.-length tape)]
      (reduce-kv (fn [_ k v] (.set index k (.-length values)) (.push values v)) nil attrs)
      (.push tape op-element (:tag node) index values attrs 0)
      (run! #(compile-tape! tape %) (:children node))
      (aset tape (+ pos 5) (.-length tape)))

    (and (map? node) (keyword-identical? :text (:kind node)) (string? (:text node))
         (== 2 (count node)))
    (.push tape op-text (:text node))

    (and (map? node) (keyword-identical? :opaque-component (:kind node)) (== 3 (count node))
         (string? (:name node)) (map? (:props node)) (== 1 (count (:props node)))
         (vector? (get (:props node) "argv")))
    (.push tape op-component (:name node) (get (:props node) "argv"))

    :else (.push tape op-other node)))

(defonce ^:private tape-cache (js/WeakMap.))

(defn- baseline-tape [baseline]
  (or (.get tape-cache baseline)
      (let [tape #js []]
        (compile-tape! tape baseline)
        (.set tape-cache baseline tape)
        tape)))

;; Epoch-stamped scratch slots detect a visible attribute key seen twice in one
;; element without allocating a set per element.
(defonce ^:private attr-stamps #js [(js/Int32Array. 32) 0])

(defn- stamps-for [n]
  (when (> n (.-length (aget attr-stamps 0)))
    (aset attr-stamps 0 (js/Int32Array. (* 2 n))))
  (aset attr-stamps 1 (inc (aget attr-stamps 1)))
  (aget attr-stamps 0))

(defn- attribute-matches? [baseline-value value]
  ;; normalize-visible-value is the identity for these.
  (if (or (string? value) (number? value) (nil? value) (boolean? value) (keyword? value))
    (= baseline-value value)
    (= baseline-value (normalize-visible-value value))))

(defn- match-attributes?
  "Whether the visible attributes of the raw `attributes` (plus the id and
  class of a Hiccup tag's #js [tag id class] `descriptor`, when the map does
  not set them) equal the baseline element's at tape position pos."
  [tape pos attributes descriptor]
  (let [^js index (aget tape (+ pos 2))
        ^js values (aget tape (+ pos 3))
        stamps (stamps-for (.-length values))
        epoch (aget attr-stamps 1)
        step (fn [n key value]
               (let [slot (.get index key)]
                 (if (and (some? slot)
                          (not (== epoch (aget stamps slot)))
                          (attribute-matches? (aget values slot) value))
                   (do (aset stamps slot epoch) (inc n))
                   (reduced -1))))
        n (reduce-visible-attributes step 0 attributes)
        id (when descriptor (aget descriptor 1))
        class (when descriptor (aget descriptor 2))
        n (if (and id (>= n 0) (not (contains? attributes :id)))
            (unreduced (step n "id" id))
            n)
        n (if (and class (>= n 0)
                   (not (or (contains? attributes :class) (contains? attributes :className))))
            (unreduced (step n "class" class))
            n)]
    (== n (.-length values))))

(declare match-value!)

(defn- match-text! [^js tape ^js cur end text]
  (let [pos (aget cur 0)]
    (if (and (< pos end) (== op-text (aget tape pos)) (identical? text (aget tape (inc pos))))
      (do (aset cur 0 (+ pos 2)) true)
      false)))

(defn- match-final! [^js tape ^js cur end node]
  (let [pos (aget cur 0)]
    (if (and (< pos end) (== op-other (aget tape pos)) (= (aget tape (inc pos)) node))
      (do (aset cur 0 (+ pos 2)) true)
      false)))

(defn- match-component!
  "Match a Hiccup component vector or interop form whose arguments start at
  index `start` of form. Equivalent to comparing its opaque node with `=`."
  [^js tape ^js cur end form start name-fn node-fn]
  (let [pos (aget cur 0)]
    (if (and (< pos end) (== op-component (aget tape pos)))
      (let [argv (aget tape (+ pos 2))
            n (count form)]
        (if (and (= (aget tape (+ pos 1)) (name-fn form))
                 (== (count argv) (max 0 (- n start)))
                 (loop [i start]
                   (if (< i n)
                     (if (attribute-matches? (nth argv (- i start)) (nth form i))
                       (recur (inc i))
                       false)
                     true)))
          (do (aset cur 0 (+ pos 3)) true)
          false))
      (match-final! tape cur end (node-fn form)))))

(defn- match-indexed! [tape cur end v start]
  (let [n (count v)]
    (loop [i start]
      (if (< i n)
        (if (match-value! tape cur end (nth v i)) (recur (inc i)) false)
        true))))

(defn- match-element! [^js tape ^js cur end react? form]
  (let [pos (aget cur 0)]
    (and (< pos end)
         (== op-element (aget tape pos))
         (let [props (when react? (gobj/get form "props"))
               descriptor (when-not react? (hiccup-tag-parts (nth form 0)))
               second-value (when-not react? (nth form 1 nil))
               attributes (if react? props (when (map? second-value) second-value))
               subtree-end (aget tape (+ pos 5))]
           (and (= (aget tape (+ pos 1)) (if react? (gobj/get form "type") (aget descriptor 0)))
                (or (match-attributes? tape pos attributes descriptor)
                    ;; Duplicate keys or a mismatch: compare exactly.
                    (= (aget tape (+ pos 4))
                       (visible-attributes
                         (aget (element-parts (PendingElement. (if react? :react :hiccup) form)) 1))))
                (do (aset cur 0 (+ pos 6))
                    (if react?
                      (match-value! tape cur subtree-end (gobj/get props "children"))
                      (match-indexed! tape cur subtree-end form (if (map? second-value) 2 1))))
                (== subtree-end (aget cur 0)))))))

(defn- match-value!
  "Match the visible nodes of raw value, in order, against the tape from the
  cursor up to `end`, advancing the cursor. Mirrors `walk-nodes`."
  [tape cur end value]
  (cond
    (nil? value) true

    (react-element? value)
    (let [type (gobj/get value "type")]
      (cond
        (string? type) (match-element! tape cur end true value)
        (= "symbol" (js* "typeof ~{}" type))
        (match-value! tape cur end (gobj/get (gobj/get value "props") "children"))
        :else (match-final! tape cur end (react-component-node value))))

    (vector? value)
    (let [kind (head-kind (nth value 0 nil))]
      (cond
        (== kind head-element) (match-element! tape cur end false value)
        (== kind head-fragment)
        (match-indexed! tape cur end value (if (map? (nth value 1 nil)) 2 1))
        (== kind head-interop)
        (match-component! tape cur end value 2 interop-component-name interop-component-node)
        (== kind head-component)
        (match-component! tape cur end value 1 hiccup-component-name hiccup-component-node)
        :else (match-indexed! tape cur end value 0)))

    (array? value)
    (let [n (alength value)]
      (loop [i 0]
        (if (< i n)
          (if (match-value! tape cur end (aget value i)) (recur (inc i)) false)
          true)))

    (and (sequential? value) (not (string? value)))
    (loop [s (seq value)]
      (if s
        (if (match-value! tape cur end (first s)) (recur (next s)) false)
        true))

    (or (string? value) (number? value) (keyword? value) (symbol? value))
    (match-text! tape cur end (str value))

    :else true))

(defn- baseline-matches?
  "Equivalent to (= baseline (realize-node node)) for a pending element."
  [baseline ^PendingElement node]
  (let [tape (baseline-tape baseline)
        cur #js [0]
        end (.-length tape)]
    (and (match-element! tape cur end (keyword-identical? :react (.-source node)) (.-form node))
         (== end (aget cur 0)))))

(defn output-matches?
  "Whether render output value, a single host element, normalizes to
  baseline: (= [baseline] (normalize-nodes value)), without normalizing."
  [baseline value]
  (let [nodes (flat-nodes value)]
    (and (== 1 (count nodes))
         (pending-element? (first nodes))
         (baseline-matches? baseline (first nodes)))))

(defn- find-nth-host-child
  "Walk raw children without allocating PendingElements or lazy-seqs for
  skipped siblings. Returns the PendingElement at index (decrementing counter[0]),
  or nil if fewer than index+1 host elements exist."
  [value counter]
  (cond
    (nil? value) nil

    (vector? value)
    (let [kind (head-kind (nth value 0 nil))]
      (cond
        (== kind head-element)
        (let [rem (aget counter 0)]
          (if (zero? rem)
            (PendingElement. :hiccup value)
            (do (aset counter 0 (dec rem)) nil)))

        (== kind head-fragment)
        (let [n (count value)
              start (if (and (> n 1) (map? (nth value 1))) 2 1)]
          (loop [i start]
            (when (< i n)
              (or (find-nth-host-child (nth value i) counter)
                  (recur (inc i))))))

        (or (== kind head-interop) (== kind head-component))
        nil

        :else
        (let [n (count value)]
          (loop [i 0]
            (when (< i n)
              (or (find-nth-host-child (nth value i) counter)
                  (recur (inc i))))))))

    (react-element? value)
    (let [type (gobj/get value "type")]
      (cond
        (string? type)
        (let [rem (aget counter 0)]
          (if (zero? rem)
            (PendingElement. :react value)
            (do (aset counter 0 (dec rem)) nil)))

        (= "symbol" (js* "typeof ~{}" type))
        (find-nth-host-child (gobj/get (gobj/get value "props") "children") counter)

        :else nil))

    (array? value)
    (let [n (alength value)]
      (loop [i 0]
        (when (< i n)
          (or (find-nth-host-child (aget value i) counter)
              (recur (inc i))))))

    (and (sequential? value) (not (string? value)))
    (loop [s (seq value)]
      (when s
        (or (find-nth-host-child (first s) counter)
            (recur (next s)))))

    :else nil))

(defn- nth-pending-child [node index]
  (when (and (integer? index) (not (neg? index)))
    (find-nth-host-child (raw-children node) #js [index])))

(defn- pending-root-matches? [^PendingElement node {:keys [tag id classes]}]
  (let [form (.-form node)]
    (if (keyword-identical? :react (.-source node))
      (let [props (gobj/get form "props")
            node-tag (gobj/get form "type")
            node-id (when props (gobj/get props "id"))
            node-class (when props (or (gobj/get props "class") (gobj/get props "className") ""))]
        (and (= (str/lower-case (str tag)) (str/lower-case (str node-tag)))
             (or (str/blank? id) (= id node-id))
             (or (str/blank? classes)
                 (= (set (remove str/blank? (str/split classes #"\s+")))
                    (set (remove str/blank? (str/split (str node-class) #"\s+")))))))
      (let [descriptor (hiccup-tag (first form))
            second-value (second form)
            attributes (when (map? second-value) second-value)
            node-id (or (when attributes (or (:id attributes) (get attributes "id")))
                        (:id descriptor))
            node-class (or (when attributes
                             (or (:class attributes) (:className attributes)
                                 (get attributes "class") (get attributes "className")))
                           (when (seq (:classes descriptor))
                             (str/join " " (:classes descriptor)))
                           "")]
        (and (= (str/lower-case (str tag)) (str/lower-case (str (:tag descriptor))))
             (or (str/blank? id) (= id (if (keyword? node-id) (name node-id) (str node-id))))
             (or (str/blank? classes)
                 (= (set (remove str/blank? (str/split classes #"\s+")))
                    (set (remove str/blank? (str/split (str (if (coll? node-class)
                                                              (str/join " " (remove nil? node-class))
                                                              node-class))
                                                       #"\s+"))))))))))

(defn- selected-pending
  "The selected node of a render output, unrealized (or nil)."
  [render-value route]
  (let [root
        ;; Fast path: single Hiccup host vector or single React host element.
        (cond
          (and (vector? render-value)
               (== head-element (head-kind (nth render-value 0 nil))))
          (let [node (PendingElement. :hiccup render-value)]
            (when (pending-root-matches? node (:root route)) node))

          (and (react-element? render-value) (string? (gobj/get render-value "type")))
          (let [node (PendingElement. :react render-value)]
            (when (pending-root-matches? node (:root route)) node))

          :else
          (let [roots (filterv pending-element? (flat-nodes render-value))
                matches (filterv #(pending-root-matches? % (:root route)) roots)]
            (when (= 1 (count matches)) (first matches))))]
    (reduce (fn [node index]
              (when node (nth-pending-child node index)))
            root (:indices route))))

(defn- selected-branch [render-value route]
  (some-> (selected-pending render-value route) realize-node))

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
        ;; Compared like a counterfactual render: streamed against the first.
        second-node (when first-branch (selected-pending (render-fn) route))]
    (cond
      (nil? first-branch) {:error "The selected DOM branch was not found in the component output."}
      (not (and second-node (baseline-matches? first-branch second-node)))
      {:error "The selected component render output is nondeterministic."}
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
    (when (reference-value? app-db)
      (.set index app-db []))
    (doseq [path paths]
      (let [vpath (vec path)
            n (count vpath)]
        (loop [i 0 cur app-db]
          (when (and (< i n) (reference-value? cur))
            (let [seg (nth vpath i)]
              (when-not (= tracker-wildcard seg)
                (let [next-val (get cur seg)]
                  (when (reference-value? next-val)
                    (when-not (.has index next-val)
                      (.set index next-val (subvec vpath 0 (inc i))))
                    (recur (inc i) next-val)))))))))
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
  reads; those fields become counterfactual candidates.

  Each input has its own read log, so a path is attributed to the
  subscription (or the arguments) whose value delivered it:
  {:reactions [paths-of-each-reaction ...] :argv paths}. Every list is empty
  when the render cannot run on tracked values."
  [{:keys [render-fn route argv-slot] :as oracle} reactions app-db candidate-paths]
  (if (or (:error oracle) (not (fn? render-fn)))
    {:reactions (mapv (constantly []) reactions) :argv []}
    (let [index (identity-index app-db candidate-paths)
          snapshots (mapv (fn [reaction] [reaction (.-state ^clj reaction) (tracker/read-log)])
                          reactions)
          argv-reads (tracker/read-log)
          original-argv (:value argv-slot)]
      (try
        (doseq [[reaction state reads] snapshots]
          (set! (.-state ^clj reaction) (track-value reads index state)))
        (when argv-slot
          (set! (.-argv ^clj (:target argv-slot)) (track-value argv-reads index original-argv)))
        ;; Walking the output reads every visible value. When it equals the
        ;; baseline, the streaming matcher has walked all of it without
        ;; normalizing; otherwise realize the whole branch.
        (let [node (selected-pending (render-fn) route)
              baseline (:baseline oracle)]
          (when (and node (not (and baseline (baseline-matches? baseline node))))
            (realize-node node)))
        {:reactions (mapv (fn [[_ _ reads]] (tracker/recorded-paths reads)) snapshots)
         :argv (tracker/recorded-paths argv-reads)}
        (catch :default _ {:reactions (mapv (constantly []) reactions) :argv []})
        (finally
          (when argv-slot (set! (.-argv ^clj (:target argv-slot)) original-argv))
          (doseq [[reaction state _] snapshots]
            (set! (.-state ^clj reaction) state)))))))

(defn- variant-pairs
  "[slot variant] pairs for the candidate variants of baseline, without
  variants equal to it or to an earlier one. A slot is the variant's position
  in its kind's fixed list, so it names the same kind of change (zero, max,
  empty, ...) for every value of that kind."
  [baseline values]
  (loop [i 0
         values (seq values)
         seen #{}
         out []]
    (if-let [[v & more] values]
      (if (or (= baseline v) (contains? seen v))
        (recur (inc i) more seen out)
        (recur (inc i) more (conj seen v) (conj out [i v])))
      out)))

(defn- variant-kind [value]
  (cond
    (nil? value) :nil
    (boolean? value) :boolean
    (number? value) :number
    (string? value) :string
    (keyword? value) :keyword
    (map? value) :map
    (vector? value) :vector
    (set? value) :set
    (sequential? value) :seq
    :else :other))

(defn- scalar-variant-pairs [value]
  (variant-pairs
    value
    (cond
      (nil? value) [sentinel false 0 ""]
      (boolean? value) [(not value)]
      ;; A confirmed path stops at its first visible change. Extremes come
      ;; early because they cross every threshold and move a sort key past
      ;; every other item, in either direction.
      (number? value) [0 js/Number.MAX_SAFE_INTEGER js/Number.MIN_SAFE_INTEGER
                       1 -1 (inc value) (dec value) (- value)]
      (string? value) ["" (str value "__re_frame_vertica__")
                       (str "__re_frame_vertica__" value)]
      (keyword? value) [sentinel (keyword (namespace value) (str (name value) "-perturbed"))]
      (symbol? value) ['re-frame.vertica.causal/perturbed]
      :else [sentinel nil])))

(defn- scalar-variants [value]
  (mapv second (scalar-variant-pairs value)))

(defn- unique-map-key [value]
  (loop [index 0]
    (let [candidate (keyword "re-frame.vertica.causal" (str "perturbed-" index))]
      (if (contains? value candidate)
        (recur (inc index))
        candidate))))

(defn- collection-variant-pairs [value]
  (variant-pairs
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

(defn- value-variant-pairs [value]
  (if (coll? value) (collection-variant-pairs value) (scalar-variant-pairs value)))

(defn- prefer-slot
  "Move the pair whose slot is `slot` to the front."
  [pairs slot]
  (if-let [preferred (and (some? slot) (first (filter #(= slot (first %)) pairs)))]
    (into [preferred] (remove #(identical? preferred %)) pairs)
    pairs))

(defn- value-variants [value]
  (mapv second (value-variant-pairs value)))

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

(defn- perturbations
  "Counterfactual app-dbs for path: {:values dbs} plus, for a leaf value,
  the :kind of value and the variant :slots parallel to :values. `preferred`
  maps a kind to the slot to try first."
  [app-db path preferred]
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
                  kind (variant-kind current)
                  pairs (prefer-slot (if present? (value-variant-pairs current) (scalar-variant-pairs nil))
                                     (get preferred kind))
                  variants (seq (map second pairs))]
              (if-not variants
                {:values [] :reason "No safe counterfactual value exists for this path."}
                (let [first-leaf (replace-child cursor key (first variants))]
                  (if-not (:ok? first-leaf)
                    {:values [] :reason (:reason first-leaf)}
                    {:kind kind
                     :slots (map first pairs)
                     :values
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

(defn- counterfactual-result
  [{:keys [replay replay-with-paths baseline-replay prop-sources oracle]} counterfactual-db perturbed-paths]
  (try
    (let [replayed (if (and replay-with-paths perturbed-paths)
                     (replay-with-paths counterfactual-db perturbed-paths)
                     (replay counterfactual-db))]
      (cond
        (not (:complete? replayed))
        {:error (or (:reason replayed) "Subscription replay was incomplete.")}
        (or (:unchanged? replayed)
            (and (not (contains? replayed :unchanged?))
                 (unchanged-replay? baseline-replay replayed)))
        {:changed? false}
        :else
        (with-counterfactual-state
          replayed prop-sources oracle
          (fn []
            (let [node (selected-pending ((:render-fn oracle)) (:route oracle))]
              {:changed? (or (nil? node) (not (baseline-matches? (:baseline oracle) node)))})))))
    (catch :default error
      {:error (or (ex-message error) (str error))})))

(def ^:private max-batch-size 64)

(defn- path-disjoint?
  "True when neither path is a prefix of the other."
  [a b]
  (let [n (min (count a) (count b))]
    (loop [i 0]
      (if (< i n)
        (if (= (nth a i) (nth b i))
          (recur (inc i))
          true)
        false))))

(defn- path-spec
  "Inspect `path` in `app-db` and return {:path :variants} when replaceable, or
  {:reason ...} when not."
  [app-db path]
  (if (empty? path)
    {:path path :root? true :variants (vec (value-variants app-db))}
    (loop [cursor app-db
           remaining path]
      (if (= 1 (count remaining))
        (let [key (first remaining)]
          (if (set? cursor)
            {:path path :set? true :variants [nil]}
            (let [present? (cond
                             (map? cursor) (contains? cursor key)
                             (vector? cursor) (and (integer? key) (<= 0 key) (< key (count cursor)))
                             :else false)
                  current (when present? (get cursor key))
                  variants (vec (if present? (value-variants current) (scalar-variants nil)))]
              (if (empty? variants)
                {:reason "No safe counterfactual value exists for this path."}
                (let [check (replace-child cursor key (first variants))]
                  (if (:ok? check)
                    {:path path :variants variants}
                    {:reason (:reason check)}))))))
        (let [key (first remaining)
              child (cond
                      (map? cursor) (when (contains? cursor key) (get cursor key))
                      (vector? cursor) (when (and (integer? key) (<= 0 key) (< key (count cursor)))
                                         (get cursor key))
                      :else nil)]
          (if (nil? child)
            {:reason "The candidate path has no replaceable parent in the current app-db."}
            (recur child (rest remaining))))))))

(defn- apply-path-variant [app-db path variant]
  (if (empty? path)
    variant
    (loop [cursor app-db
           remaining path
           frames []]
      (if (= 1 (count remaining))
        (let [res (replace-child cursor (first remaining) variant)]
          (when (:ok? res)
            (rebuild-path (:value res) frames)))
        (let [key (first remaining)
              child (get cursor key)]
          (recur child (rest remaining) (conj frames [cursor key])))))))

(defn- batch-databases
  "Build a lazy sequence of counterfactual app-dbs that perturb every path in
  `specs` simultaneously (one variant index per DB)."
  [app-db specs]
  (let [max-variants (reduce max 0 (map #(count (:variants %)) specs))]
    (map (fn [vi]
           (reduce (fn [db {:keys [path variants]}]
                     (let [v (nth variants (mod vi (count variants)))]
                       (apply-path-variant db path v)))
                   app-db specs))
         (range max-variants))))

(defn- select-disjoint-batch
  "Take up to `limit` paths from `paths` starting at `index` that can be
  perturbed simultaneously without overlapping. Returns {:specs [...] :next-index i}
  when at least 2 disjoint replaceable paths are found, or nil to fall back to
  single-path classification."
  [app-db paths index limit]
  (when (and (> limit 1) (< (inc index) (count paths)))
    (loop [i index
           specs []]
      (if (or (>= (count specs) limit) (>= i (count paths)))
        (when (> (count specs) 1)
          {:specs specs :next-index i})
        (let [p (nth paths i)]
          (if (or (empty? p)
                  (not-every? #(path-disjoint? (:path %) p) specs))
            (when (> (count specs) 1)
              {:specs specs :next-index i})
            (let [spec (path-spec app-db p)]
              (if (:reason spec)
                (when (> (count specs) 1)
                  {:specs specs :next-index i})
                (recur (inc i) (conj specs spec))))))))))

(defn classifier
  "Incremental counterfactual classification of candidate app-db paths. Each
  `classify-step!` evaluates at most one counterfactual, so callers can spread
  the work over many event-loop turns. Live state is fully restored after every
  step. Uses adaptive group testing: consecutive rejections double the batch
  size (up to 64) to reject sparse irrelevant paths in O(K log N) replays while
  keeping dense workloads at batch size 1."
  [{:keys [app-db paths replay replay-with-paths prop-sources oracle root-reaction]}]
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
     :replay-with-paths replay-with-paths
     :prop-sources prop-sources
     :oracle oracle
     :setup setup
     ;; {:index next-path
     ;;  :pending-batches stack of split batches [specs ...] from bisection
     ;;  :batch-size current adaptive batch size (1..max-batch-size)
     ;;  :current {:path :remaining :successful :failure}
     ;;         or {:batch? true :specs :paths :remaining :successful}
     ;;  :results {path classification}}
     :progress (atom {:index 0 :pending-batches [] :batch-size 1 :current nil :results {}
                      :log #js []
                      ;; {value-kind variant-slot} that last confirmed a path
                      :preferred {}})}))

(defn classifier-done? [{:keys [paths progress]}]
  (let [{:keys [index pending-batches current]} @progress]
    (and (nil? current) (empty? pending-batches) (>= index (count paths)))))

(defn classifier-results [{:keys [progress]}]
  (:results @progress))

(defn classifier-log
  "Append-only JS array of [path classification] in the order paths finished,
  so consumers can absorb new results incrementally."
  [{:keys [progress]}]
  (:log @progress))

(defn- log-result! [progress path classification]
  (.push (:log @progress) [path classification]))

(defn- finish-path [progress path classification]
  (log-result! progress path classification)
  (swap! progress
         (fn [state]
           (let [next-batch (case (:status classification)
                              :rejected (min max-batch-size (* 2 (:batch-size state)))
                              1)]
             (-> state
                 (assoc :current nil :batch-size next-batch)
                 (assoc-in [:results path] classification))))))

(defn- finish-batch-rejected [progress batch-paths]
  (doseq [p batch-paths] (log-result! progress p {:status :rejected}))
  (swap! progress
         (fn [state]
           (let [results (reduce (fn [r p] (assoc r p {:status :rejected}))
                                 (:results state) batch-paths)]
             (assoc state
                    :current nil
                    :batch-size (min max-batch-size (* 2 (:batch-size state)))
                    :results results)))))

(defn- bisect-batch! [progress specs]
  (let [mid (quot (count specs) 2)
        left (subvec specs 0 mid)
        right (subvec specs mid)]
    (swap! progress
           (fn [state]
             (-> state
                 (assoc :current nil
                        :batch-size (max 1 (quot (:batch-size state) 2)))
                 ;; Push right first so left is processed first (preserves path order).
                 (update :pending-batches conj right left))))))

(defn- start-single-path! [progress app-db path]
  (let [{databases :values :keys [reason kind slots]}
        (perturbations app-db path (:preferred @progress))]
    (if (empty? databases)
      (finish-path progress path {:status :inconclusive :reason reason})
      (swap! progress assoc :current {:path path :remaining (seq databases)
                                      :kind kind :slots (seq slots)
                                      :successful 0 :failure nil}))))

(defn- start-batch! [progress app-db specs]
  (if (= 1 (count specs))
    (start-single-path! progress app-db (:path (first specs)))
    (swap! progress assoc :current {:batch? true
                                    :specs specs
                                    :paths (mapv :path specs)
                                    :remaining (seq (batch-databases app-db specs))
                                    :successful 0})))

(defn classify-step!
  "Advance the classifier by one unit of work. Returns true while work remains."
  [{:keys [app-db paths progress setup] :as classifier}]
  (let [{:keys [index pending-batches batch-size current]} @progress]
    (cond
      ;; Active batch counterfactual.
      (and current (:batch? current))
      (let [{:keys [specs remaining successful] batch-paths :paths} current]
        (if (seq remaining)
          (let [result (counterfactual-result
                         (assoc classifier :baseline-replay (:baseline-replay @setup))
                         (first remaining)
                         batch-paths)]
            (if (or (:changed? result) (:error result))
              (bisect-batch! progress specs)
              (swap! progress assoc :current
                     (assoc current :remaining (next remaining)
                            :successful (inc successful)))))
          (if (pos? successful)
            (finish-batch-rejected progress batch-paths)
            (bisect-batch! progress specs))))

      ;; Active single-path counterfactual.
      current
      (let [{:keys [path remaining successful failure kind slots]} current]
        ;; Counterfactual databases can be falsey (`false`, `nil`).
        (if (seq remaining)
          (let [result (counterfactual-result
                         (assoc classifier :baseline-replay (:baseline-replay @setup))
                         (first remaining)
                         [path])]
            (cond
              (:changed? result)
              (do
                ;; Neighboring paths tend to change the render the same way
                ;; (e.g. sort keys before vs after the selected row), so try
                ;; this kind of variant first for the next value of this kind.
                (when (and kind slots)
                  (swap! progress assoc-in [:preferred kind] (first slots)))
                (finish-path progress path {:status :confirmed}))
              (:error result) (swap! progress assoc :current
                                     (assoc current :remaining (next remaining)
                                            :slots (next slots)
                                            :failure (or failure (:error result))))
              :else (swap! progress assoc :current
                           (assoc current :remaining (next remaining)
                                  :slots (next slots)
                                  :successful (inc successful)))))
          (finish-path progress path
                       (cond
                         failure {:status :inconclusive :reason failure}
                         (pos? successful) {:status :rejected}
                         :else {:status :inconclusive
                                :reason "No counterfactual render completed."}))))

      ;; Pop a bisected sub-batch if any remain.
      (seq pending-batches)
      (let [specs (peek pending-batches)]
        (swap! progress update :pending-batches pop)
        (start-batch! progress app-db specs))

      ;; Pull next path (or disjoint batch) from `paths`.
      (< index (count paths))
      (if-let [setup-error (:error @setup)]
        (let [path (nth paths index)]
          (swap! progress assoc :index (inc index))
          (finish-path progress path {:status :inconclusive :reason setup-error}))
        (if-let [{:keys [specs next-index]} (select-disjoint-batch app-db paths index batch-size)]
          (do
            (swap! progress assoc :index next-index)
            (start-batch! progress app-db specs))
          (let [path (nth paths index)]
            (swap! progress assoc :index (inc index))
            (start-single-path! progress app-db path)))))
    (not (classifier-done? classifier))))

(defn classify-paths
  "Classify every candidate path synchronously."
  [options]
  (let [c (classifier options)]
    (while (classify-step! c))
    (classifier-results c)))
