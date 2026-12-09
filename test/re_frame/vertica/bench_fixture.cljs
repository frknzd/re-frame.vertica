(ns re-frame.vertica.bench-fixture
  "Browser benchmark app shaped like a real re-frame UI: Form-1 components that
  subscribe inline, parameterised subscriptions, and layer-3 sorting."
  (:require [re-frame.core :as rf]
            [reagent.dom :as rdom]))

(def row-count
  (let [n (some-> (.-search js/location) (js/URLSearchParams.) (.get "n") js/parseInt)]
    (if (and n (pos? n)) n 500)))

(rf/reg-event-db ::initialize
  (fn [_ _]
    {:rows (into {}
                 (map (fn [i]
                        [i {:id i
                            :name (str "Patient " i)
                            :code (str "C" (mod (* i 7919) 10007))
                            :score (mod (* i 37) 101)
                            :flags #{:a (if (even? i) :even :odd)}
                            :meta {:ward (str "W" (mod i 9)) :age (+ 20 (mod i 60))}}]))
                 (range row-count))
     :sort-key :score
     :query ""
     :selected-id (quot row-count 2)
     :ui {:theme :dark :density :compact}}))

(rf/reg-sub ::rows (fn [db _] (:rows db)))
(rf/reg-sub ::sort-key (fn [db _] (:sort-key db)))
(rf/reg-sub ::query (fn [db _] (:query db)))
(rf/reg-sub ::selected-id (fn [db _] (:selected-id db)))
(rf/reg-sub ::theme (fn [db _] (get-in db [:ui :theme])))

(rf/reg-sub ::visible-ids
  :<- [::rows] :<- [::sort-key] :<- [::query]
  (fn [[rows sort-key query] _]
    (->> (vals rows)
         (filter #(or (= "" query) (re-find (re-pattern query) (:name %))))
         (sort-by sort-key)
         (mapv :id))))

(rf/reg-sub ::row
  :<- [::rows]
  (fn [rows [_ id]] (get rows id)))

(rf/reg-sub ::row-selected?
  :<- [::selected-id]
  (fn [selected [_ id]] (= selected id)))

(defn row-view [id]
  (let [{:keys [name code score meta]} @(rf/subscribe [::row id])
        selected? @(rf/subscribe [::row-selected? id])
        theme @(rf/subscribe [::theme])]
    [:tr {:class [(when selected? "selected") (str "theme-" (cljs.core/name theme))]
          :data-row id}
     [:td.name name]
     [:td.code code]
     [:td.score score]
     [:td.ward (:ward meta)]]))

(defn table []
  (let [ids @(rf/subscribe [::visible-ids])]
    [:table#rows
     [:tbody
      (for [id ids]
        ^{:key id} [row-view id])]]))

(defn inline-table []
  ;; One component renders every row inline.
  (let [ids @(rf/subscribe [::visible-ids])
        rows @(rf/subscribe [::rows])]
    [:table#inline-rows
     [:tbody
      (for [id ids
            :let [{:keys [name score]} (get rows id)]]
        ^{:key id} [:tr {:data-inline-row id} [:td.name name] [:td.score score]])]]))

(defn app []
  [:main
   [:h1 "re-frame.vertica bench"]
   [:section [table]]
   [:section [inline-table]]])

(defn ^:export init []
  (rf/dispatch-sync [::initialize])
  (rdom/render [app] (.getElementById js/document "app")))
