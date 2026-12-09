(ns re-frame.vertica.state)

(defonce registrations (atom {}))
(defonce selected-element (atom nil))
(defonce selection-generation (atom 0))
(defonce hover-element (atom nil))
(defonce picker-outcome (atom nil))
(defonce component-highlights-enabled? (atom true))
(defonce revision (atom 0))
(defonce node-values (atom {}))
(defonce app-db-paths (atom []))
(defonce app-db-expansions (atom {}))
(defonce runtime-warnings (atom []))
(defonce token-prefix (str (random-uuid)))
(defonce token-counter (atom 0))
;; Wall-clock budget for counterfactual path verification per snapshot. Paths
;; left unverified when it runs out are reported as inconclusive. nil disables it.
(defonce analysis-budget-ms (atom 3000))

(defn bump! [] (swap! revision inc))

(defn begin-selection! []
  (reset! app-db-expansions {})
  (swap! selection-generation inc))

(defn warn! [warning]
  (swap! runtime-warnings
         (fn [warnings]
           (->> (conj warnings warning) distinct (take-last 30) vec)))
  (bump!))

(defn reset-values! [] (reset! node-values {}))

(defn new-token! []
  (str token-prefix "/" (swap! token-counter inc)))

(defn remember-value! [token value]
  (swap! node-values assoc token value)
  token)
