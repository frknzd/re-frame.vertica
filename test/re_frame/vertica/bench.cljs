(ns re-frame.vertica.bench
  "Snapshot performance benchmark. Run with `bb bench`."
  (:require [goog.object :as gobj]
            [re-frame.core :as rf]
            [re-frame.db :as db]
            [reagent.ratom :as ratom]
            [re-frame.vertica.graph :as graph]
            [re-frame.vertica.registry :as registry]))

(defn- capturing-reaction [f]
  (let [owner #js {}]
    (ratom/run-in-reaction f owner "cljsRatom" (fn [_]) {})
    (gobj/get owner "cljsRatom")))

(defn- todos [n]
  (mapv (fn [i] {:id i :title (str "Todo " i) :done? (even? i)
                 :rank (- n i) :tags #{:a :b} :owner {:name (str "u" (mod i 7))}})
        (range n)))

(defn- time-ms [f]
  (let [start (js/performance.now)
        result (f)]
    [(- (js/performance.now) start) result]))

(defn- report [label snapshot ms]
  (let [paths (filter #(= :app-db-path (:kind %)) (:nodes snapshot))]
    (println (str label ": " (.toFixed ms 1) " ms, "
                  (count paths) " app-db paths ("
                  (count (filter #(= :confirmed (:evidence %)) paths)) " confirmed), "
                  (count (:nodes snapshot)) " nodes"
                  (when-let [r (some :reason paths)] (str " reason: " r))))))

(defn- list-scenario [n]
  ;; One list component renders every item; the selected element is one row.
  (reset! db/app-db {:todos (todos n) :filter :all :ui {:theme "dark"}})
  (rf/reg-sub ::todos (fn [db _] (:todos db)))
  (rf/reg-sub ::filter (fn [db _] (:filter db)))
  (rf/reg-sub ::visible :<- [::todos] :<- [::filter]
              (fn [[todos filter] _]
                (->> todos
                     (filter #(or (= filter :all) (:done? %)))
                     (sort-by :rank)
                     vec)))
  (let [visible (rf/subscribe [::visible])
        render (capturing-reaction
                 #(let [items @visible]
                    [:ul#list
                     (for [{:keys [id title done? owner]} items]
                       ^{:key id}
                       [:li {:class (if done? "done" "open")}
                        [:span title] [:em (:name owner)]])]))
        component #js {:tag 1 :stateNode #js {:cljsRatom render}
                       :type (fn TodoList []) :memoizedProps nil :return nil}
        root-fiber #js {:tag 5 :return component}
        row-fiber #js {:tag 5 :return root-fiber}
        rows (into-array (map (fn [_] #js {:tagName "LI" :id "" :className ""}) (range n)))
        selected (aget rows (quot n 2))
        root #js {:tagName "UL" :id "list" :className "" :children rows}]
    (doseq [row rows] (gobj/set row "parentElement" root))
    (gobj/set root "parentElement" nil)
    (gobj/set root "__reactFiber$bench" root-fiber)
    (gobj/set selected "__reactFiber$bench" row-fiber)
    (let [[ms snapshot] (time-ms #(graph/snapshot selected))]
      (report (str "list n=" n) snapshot ms))
    (ratom/dispose! render)
    (rf/clear-subscription-cache!)))

(defn- item-scenario [n]
  ;; A parent list passes one item to a child component as a prop.
  (reset! db/app-db {:todos (todos n) :filter :all})
  (rf/reg-sub ::todos (fn [db _] (:todos db)))
  (rf/reg-sub ::filter (fn [db _] (:filter db)))
  (rf/reg-sub ::visible :<- [::todos] :<- [::filter]
              (fn [[todos filter] _]
                (->> todos (filter #(or (= filter :all) (:done? %))) (sort-by :rank) vec)))
  (let [visible (rf/subscribe [::visible])
        parent-render (capturing-reaction #(into [:ul] (map (fn [t] [:li (:title t)])) @visible))
        item (nth @visible (quot n 2))
        item-component (fn TodoItem [])
        item-state #js {}
        item-props #js {:argv [item-component item]}
        _ (gobj/set item-state "props" item-props)
        filter-sub (rf/subscribe [::filter])
        item-render (capturing-reaction
                      #(let [_ @filter-sub
                             {:keys [title done? owner]}
                             (nth (gobj/get (gobj/get item-state "props") "argv") 1)]
                         [:li#item {:class (if done? "done" "open")}
                          [:span title] [:em (:name owner)]]))
        _ (gobj/set item-state "cljsRatom" item-render)
        parent #js {:tag 1 :stateNode #js {:cljsRatom parent-render}
                    :type (fn TodoList []) :memoizedProps nil :return nil}
        child #js {:tag 1 :stateNode item-state :type item-component
                   :memoizedProps item-props :return parent}
        host #js {:tag 5 :return child}
        element #js {:tagName "LI" :id "item" :className ""}]
    (gobj/set element "__reactFiber$bench" host)
    (let [[ms snapshot] (time-ms #(graph/snapshot element))]
      (report (str "item n=" n) snapshot ms))
    (doseq [r [item-render parent-render]] (when r (ratom/dispose! r)))
    (rf/clear-subscription-cache!)))

(defn- lookup-scenario [n]
  ;; A detail view finds one item by id; most read paths are rejected only
  ;; after every counterfactual variant has been rendered.
  (reset! db/app-db {:todos (todos n) :selected-id (quot n 2)})
  (rf/reg-sub ::todos (fn [db _] (:todos db)))
  (rf/reg-sub ::selected-id (fn [db _] (:selected-id db)))
  (rf/reg-sub ::selected :<- [::todos] :<- [::selected-id]
              (fn [[todos id] _] (first (filter #(= id (:id %)) todos))))
  (let [selected-sub (rf/subscribe [::selected])
        render (capturing-reaction
                 #(let [{:keys [title owner]} @selected-sub]
                    [:section#detail [:h1 title] [:p (:name owner)]]))
        component #js {:tag 1 :stateNode #js {:cljsRatom render}
                       :type (fn Detail []) :memoizedProps nil :return nil}
        host #js {:tag 5 :return component}
        element #js {:tagName "SECTION" :id "detail" :className ""}]
    (gobj/set element "__reactFiber$bench" host)
    (let [[ms snapshot] (time-ms #(graph/snapshot element))]
      (report (str "lookup n=" n) snapshot ms))
    (ratom/dispose! render)
    (rf/clear-subscription-cache!)))

(defn main [& _]
  (registry/install!)
  (rf/set-loggers! {:warn (fn [& _])})
  (gobj/set js/globalThis "React" #js {:version "18.3.1"})
  (doseq [n (or (some-> (aget js/process.env "BENCH_N") js/parseInt vector) [50 200 500])]
    (list-scenario n)
    (item-scenario n)
    (lookup-scenario n)))
