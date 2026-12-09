(ns re-frame.vertica.analysis
  "Background analysis of the selected element. Counterfactual verification
  runs in short slices between browser tasks, so the page stays responsive and
  the panel shows results as they are confirmed.

  A Web Worker cannot do this work: it needs the application's live
  subscription functions, reactions, render closures, and fibers, none of which
  can be transferred to another JavaScript realm."
  (:require [re-frame.db :as db]
            [re-frame.vertica.graph :as graph]
            [re-frame.vertica.sandbox :as sandbox]
            [re-frame.vertica.state :as state]))

(def ^:private slice-ms 10)
(def ^:private minimum-update-interval-ms 250)
(def ^:private restart-delay-ms 300)
(def ^:private restart-max-wait-ms 1500)

;; {:id n :element el :generation g :ctx ctx :error e}
(defonce ^:private job (atom nil))
(defonce ^:private job-counter (atom 0))
(defonce ^:private last-update (atom 0))
(defonce ^:private assemble-ms (atom 0))
(defonce ^:private restart-timer (atom nil))
(defonce ^:private restart-due (atom nil))

(defn- now [] (js/performance.now))

(defn- schedule-task! [f]
  (let [scheduler (.-scheduler js/globalThis)]
    (cond
      ;; Background priority yields to input and rendering.
      (and scheduler (fn? (.-postTask scheduler)))
      (.postTask scheduler f #js {:priority "background"})

      (exists? js/MessageChannel)
      (let [channel (js/MessageChannel.)]
        (set! (.. channel -port1 -onmessage)
              (fn [_]
                (.close (.-port1 channel))
                (f)))
        (.postMessage (.-port2 channel) nil))

      :else (js/setTimeout f 0))))

(defn- current? [id] (= id (:id @job)))

(defn- notify!
  "Bump the revision so the panel fetches a new snapshot. Progress updates are
  throttled relative to the cost of assembling a snapshot."
  [force?]
  (let [t (now)
        interval (max minimum-update-interval-ms (* 4 @assemble-ms))]
    (when (or force? (>= (- t @last-update) interval))
      (reset! last-update t)
      (state/bump!))))

(declare schedule-restart!)

(defn- run-slice! [id]
  (when (current? id)
    (let [{:keys [ctx]} @job
          deadline (+ (now) slice-ms)
          ;; sandbox/run first flushes Reagent's queue, so subscriptions
          ;; invalidated by an app-db change are recomputed before the check.
          result (try
                   (sandbox/run
                     (fn []
                       (case (graph/freshness ctx)
                         :current (loop []
                                    (let [more? (graph/step! ctx)]
                                      (if (and more? (< (now) deadline))
                                        (recur)
                                        (if more? ::more ::done))))
                         :pending ::pending
                         :stale ::stale)))
                   (catch :default error
                     (swap! job assoc :error error)
                     ::done))]
      (when (current? id)
        (case result
          ::more (do (notify! false) (schedule-task! #(run-slice! id)))
          ::pending (js/setTimeout #(run-slice! id) 50)
          ::stale (schedule-restart!)
          ::done (notify! true))))))

(defn- start! [element]
  (let [id (swap! job-counter inc)]
    (state/reset-values!)
    (reset! job {:id id :element element
                 :generation @state/selection-generation
                 :ctx (sandbox/run #(graph/prepare element))})
    (schedule-task! #(run-slice! id))
    @job))

(defn cancel!
  "Stop any running analysis."
  []
  (when-let [timer @restart-timer]
    (js/clearTimeout timer)
    (reset! restart-timer nil))
  (reset! restart-due nil)
  (reset! job nil))

(defn- restart-now! []
  (reset! restart-timer nil)
  (reset! restart-due nil)
  (when-let [{:keys [element ctx]} @job]
    (when (and element (.-isConnected element)
               (not= :current (sandbox/run #(graph/freshness ctx))))
      (try (start! element)
           (catch :default error
             (swap! job assoc :error error)))
      (notify! true))))

(defn- schedule-restart!
  "Re-analyze once the application settles: debounced, but at most
  `restart-max-wait-ms` after the first change."
  []
  (when-let [timer @restart-timer] (js/clearTimeout timer))
  (let [due (or @restart-due (+ (now) restart-max-wait-ms))]
    (reset! restart-due due)
    (reset! restart-timer
            (js/setTimeout restart-now! (max 0 (min restart-delay-ms (- due (now))))))))

(defonce ^:private watching
  (do (add-watch db/app-db ::analysis
                 (fn [_ _ old new]
                   ;; A running job checks freshness in every slice; a finished
                   ;; one is re-checked once the application settles.
                   (when (and @job (not (identical? old new))
                              (graph/done? (:ctx @job)))
                     (schedule-restart!))))
      true))

(defn snapshot
  "Snapshot of the current analysis for element, starting (or restarting when
  `restart?`) a background analysis when needed."
  ([element] (snapshot element false))
  ([element restart?]
   (let [current @job
         {:keys [ctx]} (if (or restart?
                               (nil? current)
                               (not (identical? element (:element current)))
                               (not= @state/selection-generation (:generation current)))
                         (start! element)
                         current)
         started (now)
         result (graph/assemble ctx)]
     (reset! assemble-ms (- (now) started))
     (cond-> result
       (:error @job)
       (update :warnings conj
               {:code :analysis-failed
                :message (str "Analysis stopped: "
                              (or (ex-message (:error @job)) (:error @job)))})))))
