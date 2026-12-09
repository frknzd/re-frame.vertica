(ns re-frame.vertica.registry
  (:require [re-frame.registrar :as registrar]
            [re-frame.subs :as subs]
            [re-frame.vertica.state :as state]))

(defonce installed? (atom false))
(defonce original-reg-sub (atom nil))

(defn- invoke-inputs [inputs-fn query-v dyn-v]
  (try
    (if (some? dyn-v)
      (inputs-fn query-v dyn-v)
      (inputs-fn query-v nil))
    (catch :default _ ::unknown)))

(defn- cache-key->query-v
  "re-frame >= 1.4.7 keys the subscription cache by
  [{:re-frame/query-v query-v ...} dyn-v]; older versions by [query-v dyn-v]."
  [k]
  (when (vector? k)
    (let [head (first k)]
      (cond
        (and (map? head) (contains? head :re-frame/query-v)) (:re-frame/query-v head)
        (vector? head) head
        :else nil))))

(defonce ^:private reverse-cache (atom [nil nil]))

(defn- reaction->query-v-index []
  (let [cache @subs/query->reaction
        [indexed index] @reverse-cache]
    (if (identical? cache indexed)
      index
      (let [index (reduce-kv (fn [m k reaction]
                               (if-let [query-v (cache-key->query-v k)]
                                 (do (.set m reaction query-v) m)
                                 m))
                             (js/Map.) cache)]
        (reset! reverse-cache [cache index])
        index))))

(defn reaction-query-v
  "Return the query vector that produced `reaction`, or nil.

  re-frame's own `query-v-for-reaction` only remembers reactions when
  goog.DEBUG or tracing is enabled, so it is always empty in release
  (advanced) builds. Fall back to a reverse lookup of re-frame's subscription
  cache, which is maintained regardless of build mode."
  [reaction]
  (when reaction
    (or (try (subs/query-v-for-reaction reaction) (catch :default _ nil))
        (.get (reaction->query-v-index) reaction))))

(defn advanced-build?
  "True when this code was compiled with Closure advanced optimizations and
  function names were minified (pseudo-names keep them readable)."
  []
  (let [n (.-name reaction-query-v)]
    (not (and (string? n) (re-find #"reaction_query_v" n)))))

(defn input-signals [{:keys [inputs-fn]} query-v dyn-v]
  (invoke-inputs inputs-fn query-v dyn-v))

(defn- instrumented-register [query-id args]
  (let [[inputs-fn computation-fn] (apply subs/sugar query-id subs/subscribe vector? args)
        generation (inc (get-in @state/registrations [query-id :generation] 0))]
    (apply @original-reg-sub query-id args)
    (let [original-handler (registrar/get-handler subs/kind query-id)
          wrapped-handler
          (with-meta
            (fn
              ([db query-v]
               (swap! state/registrations update query-id assoc
                      :latest-query query-v :latest-dyn nil)
               (original-handler db query-v))
              ([db query-v dyn-v]
               (swap! state/registrations update query-id assoc
                      :latest-query query-v :latest-dyn dyn-v)
               (original-handler db query-v dyn-v)))
            {::instrumented true})]
      (swap! state/registrations assoc query-id
             {:query-id query-id
              :inputs-fn inputs-fn
              :computation-fn computation-fn
              :handler wrapped-handler
              :generation generation
              :latest-query nil
              :latest-dyn nil})
      ;; The public registrar function would emit a duplicate-registration warning.
      ;; Replacing the handler atomically keeps re-frame's generated handler intact
      ;; while adding invocation capture around it.
      (swap! registrar/kind->id->handler assoc-in [subs/kind query-id] wrapped-handler)
      wrapped-handler)))

(defn reg-sub [query-id & args]
  (instrumented-register query-id args))

(defn- reconcile-registrations [_ _ old new]
  (let [before (get old subs/kind {})
        after (get new subs/kind {})]
    (doseq [[id registration] @state/registrations]
      (let [old-handler (get before id)
            new-handler (get after id)]
        (when (or (nil? new-handler)
                  (and (not (identical? old-handler new-handler))
                       (not (identical? (:handler registration) new-handler))
                       (not (::instrumented (meta new-handler)))))
          (swap! state/registrations dissoc id))))))

(defn install! []
  (when-not @installed?
    (let [original subs/reg-sub]
      (if (fn? original)
        (do
          (reset! original-reg-sub original)
          ;; Direct var assignment follows Closure renaming: under advanced
          ;; optimization re-frame.core/reg-sub is inlined to
          ;; (apply re-frame.subs/reg-sub ...), which reads the reassigned var.
          ;; This requires the preload to load before application namespaces.
          (set! subs/reg-sub reg-sub)
          (add-watch registrar/kind->id->handler ::reconcile reconcile-registrations)
          (reset! installed? true))
        (state/warn! {:code :registration-hook-unavailable
                      :message "Could not locate re-frame.subs/reg-sub; load the preload before application namespaces."}))))
  @installed?)
