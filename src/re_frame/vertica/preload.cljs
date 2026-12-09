(ns re-frame.vertica.preload
  (:require [re-frame.vertica.registry :as registry]
            [re-frame.vertica.ui.panel-host :as panel-host]
            [shadow.resource :as resource]))

(defonce initialized
  (do (registry/install!)
      (panel-host/install! (resource/inline "/re_frame/vertica/ui/panel.css"))
      true))

;; Programmatic panel controls. They delegate to the API installed by
;; panel-host on globalThis.__RE_FRAME_VERTICA_PANEL__ and return the resulting
;; {:open? .. :detached? ..} status, or nil when no panel is installed.

(defn ^:export show-panel!
  "Open (`visible?` true) or close (false) the panel."
  ([] (show-panel! true))
  ([visible?]
   (panel-host/call-api! (if visible? "show" "hide"))
   (panel-host/panel-status)))

(defn ^:export toggle-panel! []
  (panel-host/call-api! "toggle")
  (panel-host/panel-status))

(defn ^:export detach-panel!
  "Move the panel into a floating window, opening it first when closed."
  []
  (when-let [status (panel-host/panel-status)]
    (when-not (:open? status) (panel-host/call-api! "show"))
    (panel-host/call-api! "detach")
    (panel-host/panel-status)))

(defn ^:export attach-panel!
  "Return a detached panel to the application page."
  []
  (panel-host/call-api! "attach")
  (panel-host/panel-status))
