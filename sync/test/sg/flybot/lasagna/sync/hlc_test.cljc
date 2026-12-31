(ns sg.flybot.lasagna.sync.hlc-test
  (:require [clojure.test :refer [deftest is]]))

(deftest too-far?-test (is (true? (neg? (compare [100 9] [101 0])))))
