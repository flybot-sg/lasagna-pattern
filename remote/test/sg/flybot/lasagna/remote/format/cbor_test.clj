(ns sg.flybot.lasagna.remote.format.cbor-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.format.cbor :refer [cbor]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest cbor-test
  (let [msg {:type :change
             :sub :mine
             :change-id #uuid "00000000-0000-0000-0000-000000000001"
             :delta {[:posts {:post/id 1} :tags]
                       {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
             :at #inst "2026-12-03T00:00:00Z"
             :pattern '{:posts {{:post/id 1} (?p :when string?)}}}
        f (cbor)]
    (is (= "cbor" (format/token f)))
    (is (true? (bytes? (format/encode f msg))))
    (is (= (format/decode f (format/encode f msg)) msg))
    ;; handlers
    (let [at (java.time.Instant/ofEpochMilli 0)
          h (cbor {:handlers {'time/instant {:type java.time.Instant
                                             :write str
                                             :read #(java.time.Instant/parse
                                                      %)}}})]
      (is (= (format/decode h (format/encode h {:at at :s #{at}}))
             {:at at :s #{at}}))
      (is (like? #:error{:data {:type :no-handler}}
                 (thrown (fn [] (format/encode f {:at at})))))
      (is (like? #:error{:data {:type :no-handler}}
                 (thrown (fn [] (format/decode f (format/encode h {:at at}))))))
      (is (like? #:error{:data {:type :no-handler}}
                 (thrown (fn []
                           (format/decode (cbor {:strict? false})
                                          (format/encode h {:at at}))))))
      ;; what does not decode throws
      (is (like? some?
                 (thrown (fn []
                           (format/decode f (byte-array [0x9f 0x9f])))))))))
