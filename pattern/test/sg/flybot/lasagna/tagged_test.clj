(ns sg.flybot.lasagna.tagged-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.tagged :refer [tagged]]))

(deftest tagged-test
  (is (= "#{#net/uri \"http://a\" #net/uri \"http://b\"}"
         (let [u (fn [s] (java.net.URI. s))
               h {'net/uri {:type java.net.URI :write str}}]
           (pr-str (tagged (sorted-set (u "http://b") (u "http://a")) h nil)))))
  (is
    (=
      "{[1 #time/instant \"1970-01-01T00:01:40Z\"] :a, [1 #time/instant \"1970-01-01T00:03:20Z\"] :b}"
      (let [i (fn [s] (java.time.Instant/ofEpochSecond s))
            h {'time/instant {:type java.time.Instant :write str}}]
        (pr-str (tagged (sorted-map [1 (i 200)] :b [1 (i 100)] :a) h nil)))))
  (is
    (=
      "{#time/instant \"1970-01-01T00:05:00Z\" :c, #time/instant \"1970-01-01T00:03:20Z\" :b, #time/instant \"1970-01-01T00:01:40Z\" :a}"
      (let [i (fn [s] (java.time.Instant/ofEpochSecond s))
            h {'time/instant {:type java.time.Instant :write str}}]
        (pr-str (tagged (sorted-map-by (fn [a b] (compare b a))
                                       (i 100)
                                       :a
                                       (i 300)
                                       :c
                                       (i 200)
                                       :b)
                        h
                        nil))))))
