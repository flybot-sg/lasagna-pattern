(ns sg.flybot.playground.ui.core-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.playground.ui.core :as core :refer [decode encode]]))

(deftest decode-test
  ;; Transit roundtrip — keywords
  (is (= {:a 1 :b "hello"} (decode (encode {:a 1 :b "hello"}))))
  ;; Transit roundtrip — symbols (used in pull patterns)
  (is (= '{:users ?all} (decode (encode '{:users ?all})))))

(deftest safe-decode-test (is (= {:a 1} (#'core/safe-decode (encode {:a 1})))))
