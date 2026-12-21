(ns re-frame.vertica.causal-test
  (:require [cljs.test :refer-macros [deftest is]]
            [goog.object :as gobj]
            [react :as react]
            [re-frame.vertica.causal :as causal]
            [re-frame.vertica.react :as vertica-react]))

(deftest normalizes-visible-react-output-without-callback-identities
  (let [output (react/createElement
                 "article"
                 #js {:id "selected"
                      :className "card"
                      :style #js {:color "red" :display "block"}
                      :onClick (fn [])}
                 "Hello"
                 (react/createElement "strong" nil "Ada"))
        node (first (causal/normalize-nodes output))]
    (is (= :element (:kind node)))
    (is (= "article" (:tag node)))
    (is (= "red" (get-in node [:attrs "style" "color"])))
    (is (not (contains? (:attrs node) "onClick")))
    (is (= [:text :element] (mapv :kind (:children node))))))

(deftest fragments-normalize-to-their-visible-host-roots
  (let [output (react/createElement
                 react/Fragment nil
                 (react/createElement "span" #js {:id "one"} "One")
                 (react/createElement "span" #js {:id "two"} "Two"))]
    (is (= ["one" "two"]
           (mapv #(get-in % [:attrs "id"]) (causal/normalize-nodes output))))))

(deftest root-counterfactuals-can-use-false
  (let [current (atom true)
        replay-count (atom 0)
        render-fn #(react/createElement "div" #js {:id "root"} (str @current))
        baseline (first (causal/normalize-nodes (render-fn)))
        classifications
        (causal/classify-paths
          {:app-db true
           :paths [[]]
           :root-reaction (atom true)
           :prop-sources []
           :oracle {:render-fn render-fn
                    :route {:root {:tag "div" :id "root" :classes ""}
                            :indices []}
                    :baseline baseline}
           :replay (fn [counterfactual-db]
                     (swap! replay-count inc)
                     (reset! current counterfactual-db)
                     {:value counterfactual-db
                      :values {}
                      :reactions {}
                      :complete? true})})]
    (is (= :confirmed (get-in classifications [[] :status])))
    (is (= 2 @replay-count))))

(defn- classify [{:keys [render-fn route replay]}]
  (causal/classify-paths
    {:app-db {:value 1}
     :paths [[:value]]
     :root-reaction (atom 1)
     :prop-sources []
     :oracle {:render-fn render-fn
              :route route
              :baseline (first (causal/normalize-nodes (render-fn)))}
     :replay replay}))

(deftest selected-branch-does-not-realize-later-siblings
  (let [current (atom 1)
        realized (atom #{})
        render-fn (fn []
                    [:ul#list
                     (for [index (range 1000)]
                       (do (swap! realized conj index)
                           [:li (if (= 2 index) @current index)]))])
        result (causal/classify-paths
                 {:app-db {:value 1}
                  :paths [[:value]]
                  :root-reaction (atom 1)
                  :prop-sources []
                  :oracle {:render-fn render-fn
                           :route {:root {:tag "UL" :id "list" :classes ""} :indices [2]}
                           :baseline {:kind :element :tag "li" :attrs {} :children
                                      [{:kind :text :text "1"}]}}
                  :replay (fn [db]
                            (reset! current (:value db))
                            {:value (:value db) :values {[::value] (:value db)} :complete? true})})]
    (is (= :confirmed (get-in result [[:value] :status])))
    (is (< (count @realized) 100))))

(deftest unchanged-subscription-values-skip-rendering
  (let [renders (atom 0)
        render-fn (fn [] (swap! renders inc) [:div#root "same"])
        result (classify {:render-fn render-fn
                          :route {:root {:tag "div" :id "root" :classes ""} :indices []}
                          :replay (fn [_] {:value 1 :values {[::value] 1} :complete? true})})]
    (is (= :rejected (get-in result [[:value] :status])))
    ;; Only the baseline normalization above renders; no counterfactual does.
    (is (= 1 @renders))))

(defn- root-status [render-fn]
  (let [current (atom 1)
        render #(render-fn @current)]
    (get-in (classify {:render-fn render
                       :route {:root {:tag "ul" :id "list" :classes ""} :indices []}
                       :replay (fn [db]
                                 (reset! current (:value db))
                                 {:value (:value db) :values {[::value] (:value db)}
                                  :complete? true})})
            [[:value] :status])))

(deftest root-selection-compares-whole-branch
  ;; Selecting a component root compares the full counterfactual output with
  ;; the realized baseline; it must match realizing and comparing it.
  (let [rows (fn [f] (for [i (range 50)] ^{:key i} [:li {:data-i i} (f i)]))]
    (is (= :rejected (root-status (fn [v] [:ul#list {:on-click #(identity v)}
                                            (rows str)]))))
    (is (= :confirmed (root-status (fn [v] [:ul#list (rows #(if (= 40 %) v %))]))))
    (is (= :confirmed (root-status (fn [v] [:ul#list {:data-v v} (rows str)]))))
    (is (= :confirmed (root-status (fn [v] [:ul#list (rows str) (when (> v 5) [:li "extra"])]))))
    (is (= :confirmed (root-status (fn [v] [:ul#list [:li {:style {:width v}}]]))))
    ;; Duplicate visible keys collapse; the later entry wins.
    (is (= :rejected (root-status (fn [v] [:ul#list [:li (array-map :class (str v) "class" "x")]]))))
    (is (= :confirmed (root-status (fn [v] [:ul#list [:li (array-map "class" "x" :class (str v))]]))))
    ;; A duplicated key must not stand in for a missing one.
    (is (= :confirmed (root-status (fn [v] [:ul#list [:li (if (= 1 v)
                                                             {:class "x" :id "y"}
                                                             (array-map :class "x" "class" "x"))]]))))))

(defn- child-view [id] [:span id])

(deftest nested-component-arguments-are-visible
  (let [order (atom [1 2])
        render-fn (fn [] [:ul#list (for [id @order] ^{:key id} [child-view id])])
        result (causal/classify-paths
                 {:app-db {:order [1 2]}
                  :paths [[:order]]
                  :root-reaction (atom [1 2])
                  :prop-sources []
                  :oracle {:render-fn render-fn
                           :route {:root {:tag "UL" :id "list" :classes ""} :indices []}
                           :baseline (first (causal/normalize-nodes (render-fn)))}
                  :replay (fn [db]
                            (reset! order (:order db))
                            {:value (:order db) :values {[::order] (:order db)} :complete? true})})]
    ;; Reordering child components changes what the list shows.
    (is (= :confirmed (get-in result [[:order] :status])))))

(deftest reagent-hiccup-special-forms
  (let [[fragment-a fragment-b] (causal/normalize-nodes [:<> [:span#a "a"] [:span#b "b"]])
        [interop] (causal/normalize-nodes [:> (fn Widget []) {:size 2}])]
    (is (= ["a" "b"] [(get-in fragment-a [:attrs "id"]) (get-in fragment-b [:attrs "id"])]))
    (is (= :opaque-component (:kind interop)))
    (is (re-find #"Widget$" (:name interop)))))

(deftest reagent-render-function-is-used-without-as-element
  (let [realized (atom 0)
        render (fn [n]
                 [:ul#rows
                  (for [i (range n)]
                    (do (swap! realized inc) ^{:key i} [:li i]))])
        instance #js {:reagentRender render :props #js {:argv [render 500]}
                      :cljsRatom #js {}}
        fiber #js {:tag 1 :stateNode instance}
        element #js {:tagName "LI" :id "" :className ""}
        ul #js {:tagName "UL" :id "rows" :className ""}
        host-ul #js {:tag 5 :return fiber}
        host-li #js {:tag 5 :return host-ul}]
    (gobj/set ul "children" #js [element])
    (gobj/set element "parentElement" ul)
    (gobj/set ul "__reactFiber$raw" host-ul)
    (gobj/set element "__reactFiber$raw" host-li)
    (let [component (vertica-react/direct-reagent-owner ul)
          oracle (causal/render-oracle element component)]
      (is (nil? (:error oracle)))
      (is (= {:kind :element :tag "li" :attrs {} :children [{:kind :text :text "0"}]}
             (:baseline oracle)))
      ;; Two determinism renders, each realizing only the selected first row
      ;; (plus the lazy-seq chunk it belongs to), not all 500.
      (is (< @realized 100)))))

(deftest group-testing-rejects-sparse-paths-in-sublinear-replays
  (let [n 100
        target 73
        db {:items (mapv (fn [i] {:id i :label (str "item-" i)}) (range n))}
        paths (mapv (fn [i] [:items i :label]) (range n))
        replays (atom 0)
        current (atom (get-in db [:items target :label]))
        render-fn (fn [] [:div#item @current])
        result (causal/classify-paths
                 {:app-db db
                  :paths paths
                  :root-reaction (atom @current)
                  :prop-sources []
                  :oracle {:render-fn render-fn
                           :route {:root {:tag "div" :id "item" :classes ""} :indices []}
                           :baseline (first (causal/normalize-nodes (render-fn)))}
                  :replay (fn [counterfactual-db]
                            (swap! replays inc)
                            (let [v (get-in counterfactual-db [:items target :label])]
                              (reset! current v)
                              {:value v :values {[::item] v} :complete? true}))})]
    (is (= :confirmed (get-in result [[:items target :label] :status])))
    (is (= (dec n) (count (filter #(= :rejected (:status %)) (vals result)))))
    ;; Naive testing would take 1 + 99*3 + 1 = 299 replays; group testing takes far fewer.
    (is (< @replays 60))))

(deftest group-testing-isolates-throwing-path-without-affecting-siblings
  (let [db {:a "ok" :b "ok" :c "ok" :d "ok" :e "ok"}
        paths [[:a] [:b] [:c] [:d] [:e]]
        current (atom "ok")
        render-fn (fn [] [:div#item @current])
        result (causal/classify-paths
                 {:app-db db
                  :paths paths
                  :root-reaction (atom "ok")
                  :prop-sources []
                  :oracle {:render-fn render-fn
                           :route {:root {:tag "div" :id "item" :classes ""} :indices []}
                           :baseline (first (causal/normalize-nodes (render-fn)))}
                  :replay (fn [counterfactual-db]
                            (when (not= "ok" (:d counterfactual-db))
                              (throw (js/Error. "d blew up")))
                            (let [v (:e counterfactual-db)]
                              (reset! current v)
                              {:value v :values {[::e] v} :complete? true}))})]
    (is (= :rejected (get-in result [[:a] :status])))
    (is (= :rejected (get-in result [[:b] :status])))
    (is (= :rejected (get-in result [[:c] :status])))
    (is (= :inconclusive (get-in result [[:d] :status])))
    (is (= :confirmed (get-in result [[:e] :status])))))

;; Generative check: the streaming tape matcher must agree with normalizing the
;; output and comparing it with `=`, on near-identical random render trees.
(defn- rng [seed] (atom seed))

(defn- rand-int! [state n]
  (swap! state #(mod (+ (* % 1103515245) 12345) 2147483648))
  (mod (quot @state 65536) n))

(defn- pick! [state xs] (nth xs (rand-int! state (count xs))))

(defn- gen-child-view [_] [:span])
(defn- gen-other-view [_] [:em])

(defn- gen-node!
  "Random render node. When the node counter reaches `mutate-at`, that node
  is replaced by a different random scalar or element."
  [state counter mutate-at depth]
  (let [k (swap! counter inc)]
    ;; Negative mutate-at skews the random stream instead: later nodes differ
    ;; subtly (arguments, attribute values, child counts).
    (when (and mutate-at (= k (- mutate-at))) (rand-int! state 2))
    (if (= k mutate-at)
      (pick! (rng (+ 7 k)) ["mutated" 42 nil [:b "x"] [:div {:class "changed"}]])
      (let [attr! (fn [] (into (array-map)
                               (repeatedly (rand-int! state 4)
                                           (fn [] [(pick! state [:id :class "class" :className :data-x
                                                                 :style :on-click "key" :title :ns/title])
                                                   (pick! state [1 "a" nil true {:w 1} identity [1 2] #{:a}
                                                                 (str "v" (rand-int! state 3))])]))))
            children! (fn [] (doall (repeatedly (rand-int! state (if (< depth 3) 4 1))
                                                #(gen-node! state counter mutate-at (inc depth)))))]
        (case (rand-int! state (if (< depth 3) 11 4))
          0 (str "t" (rand-int! state 3))
          1 (rand-int! state 3)
          2 nil
          3 (pick! state [:kw 'sym ""])
          4 (into [(pick! state [:div :span :li "p" :td.name :div#x.a.b])] (cons (attr!) (children!)))
          5 (into [(pick! state [:ul :section])] (children!))
          6 (into [:<>] (children!))
          7 (map identity (children!))
          8 (apply react/createElement (pick! state ["div" "span"])
                   (clj->js (dissoc (attr!) :style :class "class" :ns/title))
                   (children!))
          9 (let [view (pick! state [gen-child-view gen-other-view])]
              (pick! state [[view (rand-int! state 2)]
                            [view {:a (rand-int! state 2)} identity]
                            [:> view {:size (rand-int! state 2)}]
                            [:f> view]]))
          10 (to-array (children!)))))))

(deftest tape-matcher-agrees-with-normalized-equality
  (doseq [seed (range 400)]
    (let [gen (fn [mutate-at]
                (let [state (rng seed)
                      counter (atom 0)]
                  [:section#root {:data-seed seed}
                   (doall (repeatedly 3 #(gen-node! state counter mutate-at 0)))]))
          baseline (first (causal/normalize-nodes (gen nil)))]
      (doseq [mutate-at [nil 1 2 3 5 8 13 -1 -2 -4 -7 -11]]
        (let [output (gen mutate-at)
              expected (= [baseline] (causal/normalize-nodes output))]
          (is (= expected (causal/output-matches? baseline output))
              (str "seed " seed " mutate-at " mutate-at)))))))

(deftest tape-matcher-compares-child-component-names-and-arguments
  (let [same? (fn [a b] (causal/output-matches? (first (causal/normalize-nodes a)) b))]
    (is (same? [:ul [gen-child-view 1]] [:ul [gen-child-view 1]]))
    (is (not (same? [:ul [gen-child-view 1]] [:ul [gen-other-view 1]])))
    (is (not (same? [:ul [gen-child-view 1]] [:ul [gen-child-view 2]])))
    (is (not (same? [:ul [gen-child-view 1]] [:ul [gen-child-view 1 2]])))
    (is (same? [:ul [gen-child-view {:on-click identity}]] [:ul [gen-child-view {:on-click inc}]]))
    (is (same? [:ul [:> gen-child-view {:size 1}]] [:ul [:> gen-child-view {:size 1}]]))
    (is (not (same? [:ul [:> gen-child-view {:size 1}]] [:ul [:> gen-other-view {:size 1}]])))
    (is (not (same? [:ul [:> gen-child-view {:size 1}]] [:ul [:> gen-child-view {:size 2}]])))))
