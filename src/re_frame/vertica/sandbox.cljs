(ns re-frame.vertica.sandbox
  "Keep counterfactual renders from leaking into the host runtime: console
  warnings, re-frame trace buffers (re-frame-10x), and subscription cache."
  (:require [clojure.string :as str]
            [re-frame.interop :as interop]
            [re-frame.loggers :as loggers]
            [re-frame.subs :as subs]
            [re-frame.trace :as trace]
            [reagent.ratom :as ratom]))

(def ^:private non-reactive-warning "re-frame: Subscribe was called outside of a reactive context")

(defn- quiet-warn [warn]
  (fn [& args]
    ;; Counterfactual renders call the render closure outside a Reagent
    ;; reaction, which makes every inline `subscribe` warn.
    (when-not (and (string? (first args)) (str/starts-with? (first args) non-reactive-warning))
      (apply warn args))))

(defn run
  "Call f with host side effects of analysis renders suppressed or undone."
  [f]
  ;; A non-reactive deref flushes Reagent's reaction queue. Flush it now, while
  ;; every reaction still has its live state, so no queued application reaction
  ;; runs while counterfactual states are installed.
  (ratom/flush!)
  (let [warn (:warn (loggers/get-loggers))
        traces @trace/traces
        cache @subs/query->reaction]
    (loggers/set-loggers! {:warn (quiet-warn warn)})
    (try
      (f)
      (finally
        (loggers/set-loggers! {:warn warn})
        ;; Drop traces emitted by analysis renders so tools such as
        ;; re-frame-10x do not record phantom subscriptions.
        (reset! trace/traces traces)
        ;; Subscriptions first created by an analysis render have no watcher and
        ;; would otherwise stay cached forever.
        (doseq [[key reaction] @subs/query->reaction
                :when (not (contains? cache key))]
          (try (interop/dispose! reaction) (catch :default _ nil)))))))
