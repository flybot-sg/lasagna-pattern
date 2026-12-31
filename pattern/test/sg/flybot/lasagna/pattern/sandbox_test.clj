(ns sg.flybot.lasagna.pattern.sandbox-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.pattern.sandbox :refer
             [check-depth! opts resolver safe-predicates too-deep?]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest check-depth!-test
  (is (like? fn? ((:resolve opts) 'string?)))
  (is (like? #:error{:data {:symbol 'slurp}}
             (thrown (fn [] ((:resolve opts) 'slurp)))))
  (is (like? #:error{:data {:form '(fn [x] x)}}
             (thrown (fn [] ((:eval-fn opts) '(fn [x] x))))))
  ;; extend the whitelist
  (is (true? (((resolver (assoc safe-predicates 'big? #(> % 100))) 'big?) 101)))
  ;; any predicate takes any value
  (is (like?
        {0 '#{number? integer? some? zero? even? nat-int?}
         "" '#{string? some? empty?}
         nil '#{nil? empty?}}
        (into
          {}
          (for [v [nil 0 1 -1.5 "" "a" :k 'x [] {:a 1} #{} inc]]
            [v (set (for [[sym pred] safe-predicates :when (pred v)] sym))]))))
  (is (like? #:error{:data {:max-depth 1}}
             (thrown (fn [] (check-depth! '{:a {:b ?b}} 1)))))
  ;; at the limit, over it, and over it in a key
  (is (= [false true true]
         (map #(too-deep? % 2) '[{:a [?x]} {:a [[?x]]} {[[1]] ?x}]))))
