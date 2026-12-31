(ns sg.flybot.lasagna.collection-examples-test
  "Runs the `:examples` of the functions in src."
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.testing :as testing]))

(deftest examples (is (= [] (testing/failing-in "src"))))
