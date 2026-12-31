(ns sg.flybot.lasagna.remote.format-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.remote.format :refer
             [binary? by-media-type by-token decode decode-bytes edn encode
              encode-bytes formats id negotiate token transit-json]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(def ^:private fs (formats))

(def ^:private at (java.time.Instant/ofEpochMilli 0))

(def ^:private handlers
  {'time/instant
     {:type java.time.Instant :write str :read #(java.time.Instant/parse %)}})

(def ^:private hfs (formats {:handlers handlers}))

(defrecord R [a])

(def ^:private msg
  {:type :change
   :sub :mine
   :change-id #uuid "00000000-0000-0000-0000-000000000001"
   :delta {[:posts {:post/id 1} :tags]
             {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
   :at #inst "2026-12-03T00:00:00Z"
   :pattern '{:posts {{:post/id 1} (?p :when string?)}}})

(deftest token-test
  (is (= ["transit+json" "edn" "transit+msgpack"] (map token fs))))

(deftest tagged-test
  ;; handlers: the same map for every format
  (let [timed {:at at :on {at #{at}}}]
    (is (= [true true true] (map #(= timed (decode % (encode % timed))) hfs)))
    (is (= "{:at #time/instant \"1970-01-01T00:00:00Z\"}"
           (encode (edn {:handlers handlers}) {:at at})))
    ;; strict: a value with no handler throws where it is sent
    (is (like? #:error{:message "No handler for java.time.Instant"}
               (thrown (fn [] (encode (transit-json) {:at at})))))
    (is (like? #:error{:data {:type :no-handler}}
               (thrown (fn [] (encode (edn) {:r (->R 1)})))))
    ;; not strict: encoding is left to the format
    (is (= {:r {:a 1}}
           (decode (transit-json {:strict? false})
                   (encode (transit-json {:strict? false}) {:r (->R 1)}))))))

(deftest reader-of-test
  ;; and a tag with none where it is read, strict or not
  (is (like? some?
             (thrown (fn []
                       (decode (first fs) (encode (first hfs) {:at at}))))))
  (is (like? some?
             (thrown
               (fn [] (decode (edn {:strict? false}) "#time/instant \"x\""))))))

(deftest decode-bytes-test
  (is (= [true true true]
         (map #(= msg (decode-bytes % (encode-bytes % msg))) fs))))

(deftest edn-test
  ;; whatever *print-length* is
  (is (true? (binding [*print-length* 1]
               (= msg (decode (edn) (encode (edn) msg)))))))

(deftest formats-test
  ;; every format: patterns, symbols, sets, maps as keys, uuids, insts
  (is (= [:transit-json :edn :transit-msgpack] (map id fs)))
  (is (= [false false true] (map binary? fs)))
  (is (= [true true true] (map #(= msg (decode % (encode % msg))) fs)))
  ;; lists stay lists
  (is (= [true true true]
         (map #(list? (get-in (decode % (encode % msg))
                              [:pattern :posts {:post/id 1}]))
           fs)))
  (is (true? (string? (encode (first fs) msg))))
  (is (true? (bytes? (encode (last fs) msg))))
  ;; what does not decode throws
  (is (like? some? (thrown (fn [] (decode (first fs) "{:a")))))
  (is (like? some? (thrown (fn [] (decode (edn) "{:a"))))))

(deftest media-range-test
  (is (nil? (by-media-type (formats) ";;")))
  (is (nil? (some-> (negotiate (formats) ";")
                    id))))

(deftest by-media-type-test
  (is (= :edn (id (by-media-type fs "application/EDN; charset=utf-8"))))
  (is (nil? (by-media-type fs "text/plain"))))

(deftest by-token-test
  (is (= :transit-msgpack (id (by-token fs "transit+msgpack")))))

(deftest negotiate-test
  (is (= :transit-json (id (negotiate fs nil))))
  (is (= :transit-json (id (negotiate fs "*/*"))))
  (is (= :edn (id (negotiate fs "application/edn"))))
  (is (= :transit-msgpack
         (id
           (negotiate
             fs
             "text/html, application/edn;q=0.5, application/transit+msgpack"))))
  (is (= :edn (id (negotiate fs "application/*;q=0.2, application/edn"))))
  (is (= :edn (id (negotiate fs "application/transit+json;q=0, */*"))))
  (is (= :edn (id (negotiate fs "application/edn, application/transit+json"))))
  (is (nil? (negotiate fs "text/html"))))
