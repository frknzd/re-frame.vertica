(ns re-frame.vertica.preload
  (:require [re-frame.vertica.registry :as registry]
            [re-frame.vertica.state :as state]
            [re-frame.vertica.ui.panel-host :as panel-host]
            [shadow.resource :as resource]))

(defonce initialized
  (do (registry/install!)
      (panel-host/install! (resource/inline "/re_frame/vertica/ui/panel.css"))
      true))

(defn set-analysis-budget-ms!
  "Limit counterfactual verification per selection to `ms` milliseconds; paths
  left unverified are shown as inconclusive. nil removes the limit."
  [ms]
  (reset! state/analysis-budget-ms ms))
