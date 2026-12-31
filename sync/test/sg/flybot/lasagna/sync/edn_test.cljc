(ns sg.flybot.lasagna.sync.edn-test
  (:require [clojure.test :refer [deftest is]]
            #?(:clj [sg.flybot.lasagna.sync.edn :refer [read tagged write]]
               :default sg.flybot.lasagna.sync.edn)
            #?(:clj [sg.flybot.lasagna.testing :refer [like? thrown]])))

(defrecord R [a])

#?(:clj (deftest read-test
          (let [handlers {'time/instant {:type java.time.Instant
                                         :write str
                                         :read #(java.time.Instant/parse %)}
                          'time/date {:type java.time.LocalDate
                                      :write str
                                      :read #(java.time.LocalDate/parse %)}}
                at (java.time.Instant/ofEpochMilli 0)
                msg {:at at
                     :on {(java.time.LocalDate/of 2026 12 3) #{at}}
                     :n 1
                     :p '(?x)}]
            ;; written as tagged elements, map keys and set members included
            (is (= "{:at #time/instant \"1970-01-01T00:00:00Z\"}"
                   (write {:at at} {:handlers handlers})))
            (is (= (read (write msg {:handlers handlers}) {:handlers handlers})
                   msg))
            ;; plain EDN needs no handlers
            (is (= {:a [1 "x" #{:k}]
                    :u #uuid "00000000-0000-0000-0000-000000000001"}
                   (read (write {:a [1 "x" #{:k}]
                                 :u #uuid
                                     "00000000-0000-0000-0000-000000000001"}))))
            ;; a value without a handler fails when written, saying which type
            (is (like? #:error{:message "No EDN handler for java.time.Instant"}
                       (thrown (fn [] (write {:at at})))))
            (is (like? #:error{:data {:type :no-edn-handler}}
                       (thrown (fn [] (write {:r (->R 1)})))))
            ;; and a tag without a reader fails when read
            (is (like? #:error{:message string?}
                       (thrown (fn [] (read "#time/instant \"x\"")))))
            ;; not strict: unhandled values are left alone
            (is (= (:at (tagged {:at at} {} false)) at)))))
