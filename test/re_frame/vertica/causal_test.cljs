(ns re-frame.vertica.causal-test
  (:require [cljs.test :refer-macros [deftest is]]
            [react :as react]
            [re-frame.vertica.causal :as causal]))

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

(defn- classify [{:keys [render-fn route replay deadline]}]
  (causal/classify-paths
    {:app-db {:value 1}
     :paths [[:value]]
     :root-reaction (atom 1)
     :prop-sources []
     :deadline deadline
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

(deftest exhausted-time-budget-leaves-paths-inconclusive
  (let [result (classify {:render-fn (fn [] [:div#root "x"])
                          :route {:root {:tag "div" :id "root" :classes ""} :indices []}
                          :deadline (dec (js/Date.now))
                          :replay (fn [db] {:value (:value db) :values {} :complete? true})})]
    (is (= {:status :inconclusive :reason causal/budget-exceeded-reason}
           (get result [:value])))))
