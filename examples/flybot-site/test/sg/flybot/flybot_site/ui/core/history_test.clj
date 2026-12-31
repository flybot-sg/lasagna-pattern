(ns sg.flybot.flybot-site.ui.core.history-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core.history :refer
             [path->state state->path]]))

(deftest path->state-test
  ;; Round-trip: state->path->state for detail
  (is (= :detail
         (:view (path->state (state->path {:view :detail :selected-id 42})))))
  ;; Round-trip: state->path->state for tag
  (is (= "clojure"
         (:tag (path->state (state->path {:view :list
                                          :tag-filter "clojure"}))))))
