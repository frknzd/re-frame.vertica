(ns re-frame.vertica.registry-test
  (:require [cljs.test :refer-macros [deftest is]]
            [re-frame.subs :as subs]
            [re-frame.vertica.registry :as registry]))

(deftest recovers-query-v-from-subscription-cache
  ;; Release builds never populate re-frame's reaction->query-v memory, so the
  ;; lookup must also work from the subscription cache alone.
  (let [current #js {}
        legacy #js {}
        unknown #js {}
        previous @subs/query->reaction]
    (try
      (swap! subs/query->reaction assoc
             [{:re-frame/query-v [::current 1] :re-frame/q ::current} nil] current
             [[::legacy 2] []] legacy)
      (is (= [::current 1] (registry/reaction-query-v current)))
      (is (= [::legacy 2] (registry/reaction-query-v legacy)))
      (is (nil? (registry/reaction-query-v unknown)))
      (is (nil? (registry/reaction-query-v nil)))
      (finally (reset! subs/query->reaction previous)))))

(deftest detects-unminified-build
  (is (false? (registry/advanced-build?))))
