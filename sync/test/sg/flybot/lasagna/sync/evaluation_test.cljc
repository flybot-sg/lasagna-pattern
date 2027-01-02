(ns sg.flybot.lasagna.sync.evaluation-test
  (:require #?(:clj [clojure.test :as t :refer [deftest is]]
               :cljr [clojure.test :refer [deftest is]])
            #?(:clj [sg.flybot.lasagna.pattern.sandbox :as sandbox]
               :cljr [sg.flybot.lasagna.pattern.sandbox :as sandbox])
            #?(:clj [sg.flybot.lasagna.pattern.schema :as schema]
               :cljr [sg.flybot.lasagna.pattern.schema :as schema]
               :cljs [sg.flybot.lasagna.sync.evaluation :refer [run]])
            #?@(:cljs []
                :default [[sg.flybot.lasagna.sync.evaluation :refer [run]]])
            #?(:clj [sg.flybot.lasagna.testing :refer [like?]])))

#?(:cljs nil
   :default (deftest compile*-test
              (is (= 3
                     (get-in (run '{:a (?a :when small?)}
                                  {:a 3}
                                  {:resolve (sandbox/resolver
                                              (assoc sandbox/safe-predicates
                                                'small? (fn [x] (< x 10))))
                                   :eval-fn nil})
                             [:result 'a])))
              (is (= [{:id 1}]
                     (get-in (run '{:xs ?xs}
                                  {:xs (reify
                                         clojure.lang.Seqable
                                           (seq [_] (list {:id 1 :pw "pw"})))}
                                  {:schema {:xs (schema/seq-of {:id :number})}
                                   :resolve nil})
                             [:result 'xs])))))

#?(:clj (deftest run-test
          ;; seqable collection objects become vectors too
          (is (= {:result '{xs [1 2]}}
                 (run '{:xs ?xs}
                      {:xs (reify
                             clojure.lang.Seqable
                               (seq [_] (list 1 2)))})))
          ;; and show only what a schema declares
          (is (= {:result '{xs [{:id 1}]}}
                 (run '{:xs ?xs}
                      {:xs (reify
                             clojure.lang.Seqable
                               (seq [_] (list {:id 1 :pw "pw"})))}
                      {:schema {:xs (schema/seq-of {:id :number})}})))
          (is (= :invalid-pattern
                 (-> (run '{:a (?a :when slurp)} {:a "/etc/passwd"})
                     :error
                     :type)))
          (is (= "Pattern too deeply nested"
                 (-> (run (reduce (fn [p _] {:a p}) '?x (range 101)) {})
                     :error
                     :message)))
          ;; failures are data
          (is (= :match-failure
                 (-> (run '{:a {:b ?b}} {:a 1})
                     :error
                     :type)))
          (is (= :invalid-pattern
                 (-> (run '{:a (? :nope)} {})
                     :error
                     :type)))
          ;; a wrong :schema is not the fault of the pattern
          (is (like? {:type :invalid-schema :message #"Not a schema.*"}
                     (-> (run '{:a ?a} {:a 1} {:schema [:map [:a :int]]})
                         :error)))
          ;; data that cannot be built is unavailable, never empty, and data can also
          ;; throw in the match: only the hook gets the exception
          (is (= [[{:type :unavailable :message "Data unavailable"}
                   {:type :exception :message "Internal server error"}]
                  [["boom" nil] ["boom" nil]]]
                 (let [seen (atom [])
                       boom (fn [] (throw (ex-info "boom" {})))]
                   [(mapv #(:error (run '{:a [?a]}
                                        %
                                        {:on-unavailable (fn [e context]
                                                           (swap! seen conj
                                                             [(ex-message e)
                                                              context]))}))
                      [boom {:a (map (fn [_] (boom)) [1])}]) @seen])))))

#?(:clj
     (deftest run-test-2
       (is (true?
             (let [r (try (run '{:xs [?a ?b]}
                               {:xs (map (fn [x] (assert (pos? x)) x) [1 -2])})
                          (catch Throwable t [:thrown (.getName (class t))]))]
               (and (map? r)
                    (not (contains? r :result))
                    (keyword? (get-in r [:error :type]))
                    (string? (get-in r [:error :message]))))))
       (is (true? (let [s (nth (iterate (fn [s] {:a s}) :any) 20000)
                        r (try (run '{:a ?a} {:a 1} {:schema s})
                               (catch Throwable t
                                 [:thrown (.getName (class t))]))]
                    (and (map? r)
                         (or (contains? r :result)
                             (and (keyword? (get-in r [:error :type]))
                                  (string? (get-in r [:error :message]))))))))
       (is (true? (let [r (try (run '{:a (?a :when small?)}
                                    {:a "x"}
                                    {:resolve (sandbox/resolver
                                                (assoc sandbox/safe-predicates
                                                  'small? (fn [x]
                                                            {:pre [(number? x)]}
                                                            (< x 10))))})
                               (catch Throwable t
                                 [:thrown (.getName (class t))]))]
                    (and (map? r)
                         (not (contains? r :result))
                         (keyword? (get-in r [:error :type]))
                         (string? (get-in r [:error :message]))))))))

#?(:clj (t/deftest compile-opts-kept-1
          (t/is (= (try (run '{:a ?a}
                             (fn [] (throw (ex-info "no user" {})))
                             {:on-unavailable
                                (fn [_ _] (throw (OutOfMemoryError. "heap")))})
                        (catch Throwable e [:threw (.getName (class e))]))
                   {:error {:type :unavailable :message "Data unavailable"}}))))
