(ns sg.flybot.playground.ui.core.views-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.playground.ui.core.views :as views :refer [app-view]]))

(deftest format-error-test
  (is (= ["HTTP 500" "validation: bad input"
          "schema: invalid at [:users :name]"]
         (map #'views/format-error
           ["HTTP 500" {:code :validation :reason "bad input"}
            {:code :schema :reason "invalid" :path [:users :name]}]))))

(deftest app-view-test
  (is (= :div.app-container
         (first (app-view {::views/db {:mode :sandbox
                                       :pattern-text ""
                                       :data nil
                                       :schema nil
                                       :active-tab :pattern}
                           ::views/dispatch! identity})))))
