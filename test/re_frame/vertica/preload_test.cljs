(ns re-frame.vertica.preload-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [goog.object :as gobj]
            [re-frame.vertica.preload :as preload]
            [re-frame.vertica.ui.panel-host :as panel-host]))

(defn- fake-api [calls]
  (let [state (atom {:open? false :detached? false})
        call! (fn [method f] (fn [] (swap! calls conj method) (f)))]
    #js {:show (call! "show" #(swap! state assoc :open? true))
         :hide (call! "hide" #(swap! state assoc :open? false :detached? false))
         :toggle (call! "toggle" #(swap! state update :open? not))
         :detach (call! "detach" #(when (:open? @state) (swap! state assoc :detached? true)))
         :attach (call! "attach" #(swap! state assoc :detached? false))
         :isOpen #(:open? @state)
         :isDetached #(:detached? @state)}))

(defn- with-api [api f]
  (let [previous (gobj/get js/globalThis panel-host/api-global)]
    (gobj/set js/globalThis panel-host/api-global api)
    (try (f)
         (finally
           (if (some? previous)
             (gobj/set js/globalThis panel-host/api-global previous)
             (js-delete js/globalThis panel-host/api-global))))))

(deftest panel-controls-delegate-to-installed-api
  (let [calls (atom [])]
    (with-api (fake-api calls)
      (fn []
        (is (= {:open? true :detached? false} (preload/show-panel! true)))
        (is (= {:open? false :detached? false} (preload/show-panel! false)))
        (is (= {:open? true :detached? false} (preload/toggle-panel!)))
        (is (= {:open? false :detached? false} (preload/toggle-panel!)))
        (testing "detach opens a closed panel first"
          (is (= {:open? true :detached? true} (preload/detach-panel!))))
        (is (= {:open? true :detached? false} (preload/attach-panel!)))
        (is (= ["show" "hide" "toggle" "toggle" "show" "detach" "attach"] @calls))))))

(deftest panel-controls-are-safe-without-a-panel
  (with-api nil
    (fn []
      (is (nil? (preload/show-panel! true)))
      (is (nil? (preload/toggle-panel!)))
      (is (nil? (preload/detach-panel!)))
      (is (nil? (preload/attach-panel!))))))
