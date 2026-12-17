(ns re-frame.vertica.ui.panel-test
  (:require [cljs.test :refer-macros [deftest is]]
            [reagent.core :as r]
            [reagent.dom.server :as rdom-server]
            [re-frame.vertica.ui.panel :as panel]))

(deftest formats-panel-render-errors
  (is (= "Unable to render value"
         (panel/panel-error-message (js/Error. "Unable to render value"))))
  (is (= "Unknown inspector rendering error"
         (panel/panel-error-message nil))))

(deftest renders-recursive-app-db-nodes-through-reagent
  (let [db-node-view (deref #'panel/db-node-view)
        state (r/atom {:collapsed-db-paths #{}
                       :expanded-default-db-paths #{}
                       :expanded-db-values {}
                       :loading-db-paths #{}
                       :app-db-association-patterns []
                       :graph {:edges []}})
        context {:state state :inspected-window js/globalThis}
        tree {:kind :map
              :path-label "[]"
              :open "{"
              :close "}"
              :child-count 2
              :all-children? false
              :children [{:key ":patient"
                          :node {:kind :map
                                 :path-label "[:patient]"
                                 :open "{"
                                 :close "}"
                                 :child-count 1
                                 :all-children? false
                                 :children [{:key ":name"
                                             :node {:kind :scalar
                                                    :path-label "[:patient :name]"
                                                    :text "\"Ada\""}}]}}
                         {:key ":visits"
                          :node {:kind :vector
                                 :path-label "[:visits]"
                                 :open "["
                                 :close "]"
                                 :child-count 2
                                 :all-children? false
                                 :children [{:key "0"
                                             :node {:kind :scalar
                                                    :path-label "[:visits 0]"
                                                    :text "1"}}
                                            {:key "1"
                                             :node {:kind :scalar
                                                    :path-label "[:visits 1]"
                                                    :text "2"}}]}}]}
        html (rdom-server/render-to-static-markup [db-node-view context tree])]
    (is (re-find #"db-tree-node" html))
    (is (re-find #"Ada" html))
    (is (re-find #"db-vector-entry" html))))

(deftest renders-five-subscription-levels-through-reagent
  (let [section-view (deref #'panel/section-view)
        nodes (mapv (fn [level]
                      {:id (str "subscription-" level)
                       :kind :subscription
                       :label (str "[:level-" level "]")
                       :preview (str level)
                       :depth level
                       :complete? true})
                    (range 5))
        section {:kind :subscription
                 :title "SUBSCRIPTIONS"
                 :identity "QUERY"
                 :value "VALUE"
                 :nodes nodes
                 :levels (mapv (fn [node]
                                 {:level (:depth node) :nodes [node]})
                               nodes)}
        state (r/atom {:collapsed-subscription-levels #{}
                       :collapsed-nodes #{}
                       :expanded-values {}
                       :loading-values #{}
                       :component-associations {}
                       :graph {:edges []}})
        context {:state state :inspected-window js/globalThis}
        html (rdom-server/render-to-static-markup
               [section-view context section {:edges []}])]
    (is (= 5 (count (re-seq #"subscription-level" html))))
    (is (re-find #"LEVEL 4" html))))

(deftest indexed-app-db-associations-match-pattern-scan
  (let [components-for-db-node (deref #'panel/components-for-db-node)
        association-index (deref #'panel/association-index)
        a {:id "a" :label "A"}
        b {:id "b" :label "B"}
        patterns [{:path [":items" "0"] :components [a]}
                  {:path [":items" "__re-frame.vertica-wildcard__"] :components [b]}
                  {:path [":other"] :components [b]}]
        scan (r/atom {:app-db-association-patterns patterns})
        indexed (r/atom {:app-db-association-patterns patterns
                         :app-db-association-index (association-index patterns)})]
    (doseq [path [[":items" "0"] [":items" "1"] [":other"] [":missing"]]]
      (is (= (components-for-db-node {:state scan} {:association-path path})
             (components-for-db-node {:state indexed} {:association-path path}))))
    (is (= [a b] (components-for-db-node {:state indexed}
                                         {:association-path [":items" "0"]})))))

(deftest splits-qualified-names-without-shortening
  (let [split (deref #'panel/split-qualified-name)]
    (is (= ["app.views/" "person-name"] (split "app.views/person-name")))
    (is (= [nil "anonymous"] (split "anonymous")))
    (is (= [nil "[:app/name]"] (split "[:app/name]")))
    (is (= [nil "a/"] (split "a/")))))

(deftest summarizes-selection-counts
  (let [summary (deref #'panel/selection-summary)]
    (is (= "1 path · 2 subscriptions · 0 props · 1 component"
           (summary [{:kind :app-db-path :nodes [{}]}
                     {:kind :subscription :nodes [{} {}]}
                     {:kind :prop :nodes []}
                     {:kind :component :nodes [{}]}])))))

(deftest polling-skips-equal-state-updates
  (let [assoc-changed! (deref #'panel/assoc-changed!)
        state (r/atom {:navigation {:parent true}})
        before @state]
    (assoc-changed! state :navigation {:parent true})
    (is (identical? before @state))
    (assoc-changed! state :navigation {:parent false})
    (is (= {:parent false} (:navigation @state)))))

(deftest renders-empty-sections-compactly
  (let [section-view (deref #'panel/section-view)
        state (r/atom {:collapsed-sections #{} :graph {:edges []}})
        html (rdom-server/render-to-static-markup
               [section-view {:state state :inspected-window js/globalThis}
                {:kind :prop :title "PROPS" :identity "ARGUMENT" :value "VALUE"
                 :empty "The component takes no arguments" :nodes []}
                {:edges []}])]
    (is (re-find #"empty-section" html))
    (is (re-find #"The component takes no arguments" html))
    (is (not (re-find #"column-headings" html)))))
