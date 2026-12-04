(ns sg.flybot.pullable.remote.format-node-test
  "`remote.format` on ClojureScript."
  (:require
   [cljs.test :refer [deftest is testing]]
   [goog.date :as gdate]
   [sg.flybot.pullable.remote.format :as format]
   [sg.flybot.pullable.remote.format.cbor :as cbor]))

(def ^:private handlers
  {'time/date {:type  gdate/Date
               :write #(.toIsoString ^js % true)
               :read  #(gdate/Date.fromIsoString %)}})

(def ^:private msg
  {:type :change :sub :mine :change-id #uuid "00000000-0000-0000-0000-000000000001"
   :delta {[:posts {:post/id 1} :tags] {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
   :at #inst "2026-12-03T00:00:00Z"
   :pattern '{:posts {{:post/id 1} (?p :when string?)}}})

(deftest round-trip-test
  (doseq [f (conj (format/formats) (cbor/cbor))]
    (testing (str (format/id f))
      (is (= msg (format/decode f (format/encode f msg))))))
  (doseq [f (format/formats)]
    (testing (str (format/id f) ": lists stay lists")
      (is (list? (get-in (format/decode f (format/encode f msg)) [:pattern :posts {:post/id 1}]))))))

(deftest handlers-test
  (let [d {:on (gdate/Date. 2026 11 3)}]
    (doseq [[plain handled] [[(format/transit-json) (format/transit-json {:handlers handlers})]
                             [(format/edn) (format/edn {:handlers handlers})]
                             [(cbor/cbor) (cbor/cbor {:handlers handlers})]]]
      (testing (str (format/id plain))
        (is (= "2026-12-03" (.toIsoString ^js (:on (format/decode handled (format/encode handled d))) true)))
        (is (thrown-with-msg? js/Error #"No handler" (format/encode plain d))
            "a value with no handler throws where it is sent")
        (is (thrown? js/Error (format/decode plain (format/encode handled d)))
            "a tag with no handler throws where it is read")))))

(deftest failed-decode-leaves-nothing-behind-test
  ;; the failing message caches :aaaa before its unknown tag; the next one
  ;; refers to its own first key, :bbbb, by cache index
  (let [f    (format/transit-json)
        bad  (format/encode (format/transit-json {:handlers handlers})
                            [{:aaaa 1} {:aaaa 2} (gdate/Date. 2026 11 3)])
        good (format/encode f [{:bbbb 1} {:bbbb 2}])]
    (is (thrown? js/Error (format/decode f bad)))
    (is (= [{:bbbb 1} {:bbbb 2}] (format/decode f good)))))
