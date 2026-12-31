(ns sg.flybot.flybot-site.ui.core-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core :refer [decode encode]]))

(deftest decode-test
  ;; Transit encode/decode roundtrip — keywords
  (is (= {:a 1 :b "hello"} (decode (encode {:a 1 :b "hello"}))))
  ;; Transit encode/decode roundtrip — nested maps
  (is (= {:posts [{:post/id 1 :post/title "Hi"}]}
         (decode (encode {:posts [{:post/id 1 :post/title "Hi"}]}))))
  ;; Transit encode/decode roundtrip — symbols (used in pull patterns)
  (is (= '{:guest {:posts ?all}} (decode (encode '{:guest {:posts ?all}})))))
