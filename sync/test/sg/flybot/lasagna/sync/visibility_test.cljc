(ns sg.flybot.lasagna.sync.visibility-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.sync.visibility :as visibility :refer
             [shown-by write-allowed?]]))

(deftest write-allowed?-test
  (is (true? (let [db (atom {:a "old"})
                   source (fn [& args] (apply (shown-by (deref db)) args))
                   shown (fn [& args]
                           (reset! db {:a "new"})
                           (apply (shown-by (deref db)) args))]
               (write-allowed? shown source {:a {:x 1}} [:a :x])))))

(deftest write-allowed?-test-2
  (is (false? (write-allowed? (shown-by {:tags ["a"]})
                              (shown-by {:tags ["a" nil]})
                              {:tags {0 "x"}}
                              [:tags 0])))
  (is (false? (write-allowed? (shown-by {:tags {0 "a"}})
                              (shown-by {:tags ["a" "secret"]})
                              {:tags {0 "x"}}
                              [:tags 0])))
  (is (false? (write-allowed? (shown-by {:tags ["a" "***"]})
                              (shown-by {:tags ["a" "secret"]})
                              {:tags {0 "x"}}
                              [:tags 0]))))

#?(:clj (deftest write-allowed?-test-3
          (is (true? (#'visibility/list-entered? :a (java.util.HashSet. [:a]))))
          (is (true?
                (#'visibility/list-entered? 0 (java.util.ArrayList. ["a"]))))
          (is (true? (#'visibility/must-match?
                      :x
                      (java.util.ArrayList. [:a :b])
                      (java.util.ArrayList.))))))

#?(:cljs nil
   :default
     (deftest write-allowed?-test-4
       (is (= {:value "x" :lists [{:path [:a] :plain ["x"]}]}
              (#'visibility/with-lists
               (shown-by {:a (delay ["x"])} force)
               [:a 0]
               {:value "x"})))
       (is (false? (let [hold (fn [v]
                                (reify
                                  clojure.lang.IDeref
                                    (deref [_] v)
                                  clojure.lang.ILookup
                                    (valAt [_ k] (get v k))
                                    (valAt [_ k nf] (get v k nf))))
                         realize (fn [x]
                                   (if (instance? clojure.lang.IDeref x)
                                     (deref x)
                                     x))]
                     (write-allowed? (shown-by {:name (hold "a*")} realize)
                                     (shown-by {:name (hold "ab")} realize)
                                     {}
                                     [:name 0]))))
       (is (false?
             (let [hold (fn [v]
                          (reify
                            clojure.lang.IDeref
                              (deref [_] v)
                            clojure.lang.ILookup
                              (valAt [_ k] (get v k))
                              (valAt [_ k nf] (get v k nf))))
                   realize
                     (fn [x]
                       (if (instance? clojure.lang.IDeref x) (deref x) x))]
               (write-allowed? (shown-by {:tags (hold #{:a})} realize)
                               (shown-by {:tags (hold #{:a :secret})} realize)
                               {:tags #{}}
                               [:tags :a]))))))
