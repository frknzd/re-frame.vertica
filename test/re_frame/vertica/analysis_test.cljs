(ns re-frame.vertica.analysis-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [goog.object :as gobj]
            [re-frame.core :as rf]
            [re-frame.db :as db]
            [re-frame.loggers :as loggers]
            [re-frame.subs :as subs]
            [re-frame.trace :as trace]
            [reagent.ratom :as ratom]
            [re-frame.vertica.analysis :as analysis]
            [re-frame.vertica.registry :as registry]
            [re-frame.vertica.sandbox :as sandbox]
            [re-frame.vertica.state :as state]))

(defn- capturing-reaction [f]
  (let [owner #js {}]
    (ratom/run-in-reaction f owner "cljsRatom" (fn [_]) {})
    (gobj/get owner "cljsRatom")))

(defn- mock-element [render-reaction]
  (let [component #js {:tag 1 :stateNode #js {:cljsRatom render-reaction}
                       :type (fn Card []) :memoizedProps nil :return nil}
        host #js {:tag 5 :return component}
        element #js {:tagName "ARTICLE" :id "card" :className "" :isConnected true}]
    (gobj/set element "__reactFiber$analysis-test" host)
    element))

(defn- app-db-labels [snapshot]
  (set (map :label (filter #(= :app-db-path (:kind %)) (:nodes snapshot)))))

(defn- wait-until [pred timeout-ms done f]
  (let [start (js/Date.now)]
    ((fn poll []
       (cond
         (pred) (f)
         (> (- (js/Date.now) start) timeout-ms) (do (is false "timed out") (done))
         :else (js/setTimeout poll 5))))))

(deftest background-analysis-reports-progress-and-completes
  (async done
    (registry/install!)
    (gobj/set js/globalThis "React" #js {:version "18.3.1"})
    (reset! db/app-db {:items (vec (range 40)) :noise 0})
    (rf/reg-sub ::items (fn [db _] (mapv identity (:items db))))
    (let [sub (rf/subscribe [::items])
          render (capturing-reaction #(let [items @sub] [:article#card (pr-str items)]))
          element (mock-element render)
          revision @state/revision
          first-snapshot (analysis/snapshot element)]
      (is (:running? (:analysis first-snapshot)))
      (is (= 40 (get-in first-snapshot [:analysis :total])))
      (wait-until
        #(not (:running? (:analysis (analysis/snapshot element))))
        5000 done
        (fn []
          (let [final (analysis/snapshot element)]
            (is (> @state/revision revision))
            (is (= 40 (get-in final [:analysis :done])))
            (is (contains? (app-db-labels final) "[:items 39]"))
            (analysis/cancel!)
            (ratom/dispose! render)
            (rf/clear-sub ::items)
            (done)))))))

(defn- element-token [snapshot]
  (:token (first (filter #(= :element (:kind %)) (:nodes snapshot)))))

(deftest unrelated-app-db-changes-do-not-interrupt-analysis
  (async done
    (gobj/set js/globalThis "React" #js {:version "18.3.1"})
    (reset! db/app-db {:items (vec (range 60)) :noise 0})
    (rf/reg-sub ::items-2 (fn [db _] (mapv identity (:items db))))
    (let [sub (rf/subscribe [::items-2])
          render (capturing-reaction #(let [items @sub] [:article#card (pr-str items)]))
          element (mock-element render)
          job-token (element-token (analysis/snapshot element))
          analysis-state #(:analysis (analysis/snapshot element))]
      ;; Unrelated churn while the job runs keeps the same job.
      (swap! db/app-db update :noise inc)
      (wait-until
        #(not (:running? (analysis-state)))
        5000 done
        (fn []
          (is (= 60 (:done (analysis-state))))
          (is (= job-token (element-token (analysis/snapshot element))))
          ;; A change to a candidate path restarts the analysis once settled.
          (swap! db/app-db assoc-in [:items 0] :changed)
          (wait-until
            #(not= job-token (element-token (analysis/snapshot element)))
            5000 done
            (fn []
              (analysis/cancel!)
              (ratom/dispose! render)
              (rf/clear-sub ::items-2)
              (done))))))))

(deftest sandbox-hides-analysis-side-effects
  (let [warnings (atom [])
        warn (:warn (loggers/get-loggers))
        traces-before @trace/traces
        cache-before @subs/query->reaction]
    (rf/reg-sub ::sandboxed (fn [db _] (:noise db)))
    (loggers/set-loggers! {:warn (fn [& args] (swap! warnings conj (first args)))})
    (try
      (sandbox/run (fn []
                     ;; Outside a reactive context: warns and caches a new reaction.
                     @(rf/subscribe [::sandboxed])
                     (swap! trace/traces conj {:id :analysis-trace})))
      (finally (loggers/set-loggers! {:warn warn})))
    (is (empty? @warnings))
    (is (= traces-before @trace/traces))
    (is (= (set (keys cache-before)) (set (keys @subs/query->reaction))))
    (rf/clear-sub ::sandboxed)))
