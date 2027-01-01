(ns sg.flybot.lasagna.pattern-test
  "clojure.test suite, runs on CLJ, CLJS and CLR."
  (:require
    #?@(:clj [[clojure.test :as t :refer [deftest is testing]]
              [sg.flybot.lasagna.pattern :as p :refer
               [match-fn rule apply-rules failure?]]
              [sg.flybot.lasagna.pattern.malli :as pm]
              [sg.flybot.lasagna.pattern.schema :as schema :refer [seq-of]]
              [malli.core :as m]]
        :cljr [[clojure.test :refer [deftest is testing]]
               [sg.flybot.lasagna.pattern :as p :refer
                [match-fn rule apply-rules failure?]]
               [sg.flybot.lasagna.pattern.schema :as schema :refer [seq-of]]]
        :cljs [[clojure.test :refer [deftest is testing]]
               [sg.flybot.lasagna.pattern :as p :refer [apply-rules failure?]]
               [sg.flybot.lasagna.pattern.malli :as pm]
               [sg.flybot.lasagna.pattern.schema :as schema :refer [seq-of]]
               [malli.core :as m]]))
  #?(:cljs (:require-macros [sg.flybot.lasagna.pattern :refer
                             [match-fn rule]])))

;;=============================================================================
;; Basic Pattern Matching
;;=============================================================================

(deftest match-fn-basic-test
  (testing "simple variable binding"
    (is (= 1 ((match-fn ?x ?x) 1)))
    (is (= "hello" ((match-fn ?x ?x) "hello"))))

  (testing "wildcard matches anything"
    (is (= :matched ((match-fn ?_ :matched) 42)))
    (is (= :matched ((match-fn ?_ :matched) "anything"))))

  (testing "map pattern matching"
    (is (= 1 ((match-fn {:a ?a} ?a) {:a 1})))
    (is (= 3 ((match-fn {:a ?a :b ?b} (+ ?a ?b)) {:a 1 :b 2})))
    (is (failure? ((match-fn {:a ?a} ?a) "not a map"))))

  (testing "nested map patterns"
    (is (= "inner" ((match-fn {:outer {:inner ?x}} ?x)
                    {:outer {:inner "inner"}}))))

  (testing "$ binding to matched value"
    (is (= {:a 1 :b 2 :sum 1}
           ((match-fn {:a ?x} (assoc $ :sum ?x)) {:a 1 :b 2})))))

;;=============================================================================
;; Sequence Patterns
;;=============================================================================

(deftest match-fn-sequence-test
  (testing "fixed-length sequence"
    (is (= [1 2] ((match-fn [?a ?b] [?a ?b]) [1 2])))
    (is (failure? ((match-fn [?a ?b] [?a ?b]) [1])))
    (is (failure? ((match-fn [?a ?b] [?a ?b]) [1 2 3]))))

  (testing "rest patterns with ?x*"
    (is (= '(2 3) ((match-fn [?first ?rest*] ?rest) [1 2 3])))
    (is (= '() ((match-fn [?first ?rest*] ?rest) [1]))))

  (testing "one-or-more with ?x+"
    (is (= '(2 3) ((match-fn [?first ?rest+] ?rest) [1 2 3])))
    (is (failure? ((match-fn [?first ?rest+] ?rest) [1])))))

;;=============================================================================
;; Optional Patterns
;;=============================================================================

(deftest match-fn-optional-test
  (testing "optional element ?x?"
    (is (= 2 ((match-fn [?a ?b?] ?b) [1 2])))
    (is (nil? ((match-fn [?a ?b?] ?b) [1])))))

;;=============================================================================
;; Constrained Matching
;;=============================================================================

(deftest match-fn-constrained-test
  ;; NOTE: :when requires runtime eval which needs SCI configured
  ;; Skip :when tests in CLJS for now, covered by the tests on Clojure
  #?(:cljs nil
     :default (testing ":when constraint"
                (is (= 4 ((match-fn (?x :when even?) ?x) 4)))
                (is (failure? ((match-fn (?x :when even?) ?x) 3)))))
  (testing ":default on nil"
    (is (= 42 ((match-fn {:a (?x :default 42)} ?x) {:a nil})))
    (is (= 42 ((match-fn {:a (?x :default 42)} ?x) {})))))

;;=============================================================================
;; Variable Unification
;;=============================================================================

(deftest match-fn-unification-test
  (testing "same variable must unify"
    (is (= 1 ((match-fn [?x ?x] ?x) [1 1])))
    (is (failure? ((match-fn [?x ?x] ?x) [1 2])))))

;;=============================================================================
;; Rule-based Transformation
;;=============================================================================

(deftest rule-test
  (testing "rule matches and transforms"
    (let [double-to-add (rule (* 2 ?x) (+ ?x ?x))]
      (is (= '(+ 5 5) (double-to-add '(* 2 5))))
      (is (nil? (double-to-add '(* 3 5))))))

  (testing "rule with multiple variables"
    (let [swap-args (rule (f ?a ?b) (f ?b ?a))]
      (is (= '(f 2 1) (swap-args '(f 1 2)))))))

(deftest apply-rules-test
  (testing "recursive rule application"
    (let [simplify-mul-2 (rule (* 2 ?x) (+ ?x ?x))
          simplify-add-0 (rule (+ 0 ?x) ?x)]
      (is (= '(+ y y)
             (apply-rules [simplify-mul-2 simplify-add-0]
                          '(+ 0 (* 2 y))))))))

;;=============================================================================
;; Failure Handling
;;=============================================================================

(deftest failure-test
  (testing "failure? predicate"
    (is (failure? ((match-fn {:a ?x} ?x) "not a map")))
    (is (not (failure? ((match-fn {:a ?x} ?x) {:a 1})))))

  (testing "failure contains diagnostic info"
    (let [result ((match-fn {:a ?x} ?x) "not a map")]
      (is (failure? result))
      (is (string? (:reason result))))))

;;=============================================================================
;; Malli Schema Integration
;;=============================================================================

;; no Malli on the CLR
#?(:cljr nil
   :default
   (deftest malli-schema-test
     (testing "a recursive schema checks and trims at each depth"
       (let [node   [:map [:n :int] [:kids [:vector [:ref ::node]]]]
             schema (pm/schema [:schema {:registry {::node node}} ::node])]
         (is (= {:n 1 :kids [{:n 2 :kids []}]}
                ((match-fn ?t ?t {:schema schema}) {:n 1 :z 0 :kids [{:n 2 :z 0 :kids []}]})))
         (is (failure? ((match-fn {:kids [{:kids [{:z ?z}]}]} ?z {:schema schema}) {})))))

     (testing "so does one that recurs through :orn and :catn"
       (let [schema (pm/schema [:schema {:registry {::tag [:orn
                                                           [:node [:catn [:name :keyword] [:body [:* [:schema [:ref ::tag]]]]]]
                                                           [:leaf :string]]}}
                                ::tag])]
         (is (= [:a [:b "x"]] ((match-fn ?t ?t {:schema schema}) [:a [:b "x"]])))))

     (testing "so does one that recurs through an :or of lists"
       (let [schema (pm/schema [:schema {:registry {::n [:or [:vector :int] [:vector [:ref ::n]]]}} ::n])]
         (is (= [[1] [[2]]] ((match-fn ?t ?t {:schema schema}) [[1] [[2]]])))))

     (testing "the :form holds a regex as its source"
       (is (= [:re "a+"] (schema/form (pm/schema [:re #"a+"])))))

     (testing "an invalid Malli form throws at pm/schema"
       (is (thrown? #?(:clj Exception :cljs js/Error) (pm/schema [:vecctor :int]))))))

(deftest schema-without-malli-test
  (testing "seq-of trims each element, checks a pattern, and refuses an edit, and a wrong schema at once"
    (let [schema {:posts (seq-of {:id :number})}]
      (is (= [{:id 1}] ((match-fn {:posts ?p} ?p {:schema schema}) {:posts [{:id 1 :password "pw"}]})))
      (is (failure? ((match-fn {:posts [{:password ?p}]} ?p {:schema schema}) {:posts [{:password "pw"}]})))
      (is (thrown? #?(:cljs js/Error :default Exception) (update-in schema [:posts 0] dissoc :id)))
      (is (thrown-with-msg? #?(:cljs ExceptionInfo :default clojure.lang.ExceptionInfo) #"Not a schema"
                            (seq-of [:number])))))
  (testing ":symbol is a leaf"
    (is (= 'x ((match-fn {:s ?s} ?s {:schema {:s :symbol}}) {:s 'x})))))

(deftest host-data-test
  (let [row  {:id 1 :pw "pw"}
        trim #(schema/filter-by-schema %2 %1)
        user {:id :number}]
    (testing "a list of the host is trimmed"
      (is (= [{:id 1}] (trim (seq-of user) #?(:clj  (java.util.ArrayList. ^java.util.Collection [row])
                                              :cljr (System.Collections.ArrayList. ^System.Collections.ICollection [row])
                                              :cljs #js [row])))))
    #?@(:cljs    [(testing "an object, a js/Map and an atom are dropped"
                    (is (= [nil nil nil] (mapv #(trim user %) [#js {:id 1} (js/Map.) (atom row)]))))]
        :default [(testing "a map of the host is trimmed"
                    (is (= {:id 1} (trim user #?(:clj  (java.util.HashMap. ^java.util.Map row)
                                                 :cljr (System.Collections.Hashtable. ^System.Collections.IDictionary row))))))])
    #?(:clj (testing "a set stays a set, and an entry, an Optional, an iterator and a stream are dropped"
              (is (= #{{:id 1}} (trim (seq-of user) (java.util.HashSet. ^java.util.Collection [row]))))
              (is (= [nil nil nil nil] (map #(trim user %) [(first (java.util.HashMap. ^java.util.Map row)) (java.util.Optional/of row)
                                                            (.iterator ^Iterable [row]) (.stream ^java.util.Collection [row])])))))
    #?(:clj (testing "an object with an iterator is dropped, unless it is a source"
              (is (= [nil true] (map #(some-> (trim user %) some?)
                                     [(reify Iterable (iterator [_] (.iterator ^Iterable [row])))
                                      (reify clojure.lang.Seqable (seq [_] (seq [row])) Iterable (iterator [_] (.iterator ^Iterable [row])))])))))
    #?(:cljs    nil
       :default (testing "a map of the host under an open map that the value picks is the same object"
                  (let [v #?(:clj  (java.util.HashMap. ^java.util.Map row)
                             :cljr (System.Collections.Hashtable. ^System.Collections.IDictionary row))]
                    (is (identical? v (trim (schema/tagged-info :s [:map] (constantly :map)) v))))))
    (testing "a value that is no collection passes"
      (is (every? some? (map #(trim user %) [1 "a" #?(:cljs (js/Uint8Array. 1) :default (byte-array 1)) #inst "2020" #?(:clj (java.net.URI. "a") :cljr (Object.) :cljs (js/URL. "http://a"))]))))))

(deftest schema-edit-test
  (is (thrown? #?(:cljs js/Error :default Exception)
               (dissoc #?(:cljr (schema/->Schema (schema/get-schema-info {:a :any})) :default (pm/schema [:map [:a :any]])) :a))))

(deftest refused-schema-test
  (doseq [schema [[:map [:name :string]]
                  {:posts [:or [:vector :any] [:map-of :any :any]]}
                  {:posts [{:id :number}]}
                  {:status #{:on :off}}
                  {:name :strnig}
                  #?@(:cljr [] :default [(m/schema [:map [:name :string]]) {:guest (m/schema :map)}])]]
    (is (thrown-with-msg? #?(:cljs ExceptionInfo :default clojure.lang.ExceptionInfo) #"pm/schema"
                          (match-fn {} :ran {:schema schema})))))

#?(:clj (t/deftest match-fn-kept-1
          (t/is (= (let [m {:name "alice" :password "x"}
                         user (reify
                                clojure.lang.ILookup
                                  (valAt [_ k] (get m k))
                                  (valAt [_ k d] (get m k d))
                                clojure.lang.Seqable
                                  (seq [_] (seq m)))]
                     ((match-fn {:user ?u}
                                (into {} ?u)
                                {:schema {:user {:name :string}}})
                       {:user user}))
                   {:name "alice"}))))

#?(:clj (t/deftest match-fn-kept-2
          (t/is (= (let [m {:name "alice" :password "x"}
                         user (reify
                                clojure.lang.ILookup
                                  (valAt [_ k] (get m k))
                                  (valAt [_ k d] (get m k d))
                                clojure.lang.Seqable
                                  (seq [_] (seq m)))
                         f (match-fn {:user ?u}
                                     (into {} ?u)
                                     {:schema {:user {:name :string}}})]
                     (= (f {:user m}) (f {:user user})))
                   true))))

#?(:clj (t/deftest match-fn-kept-3
          (t/is (= (let [m {:name "alice" :password "x"}
                         user (reify
                                clojure.lang.ILookup
                                  (valAt [_ k] (get m k))
                                  (valAt [_ k d] (get m k d))
                                clojure.lang.Seqable
                                  (seq [_] (seq m)))]
                     ((match-fn {:user ?u}
                                [(get ?u :name) (get ?u :password)]
                                {:schema {:user {:name :string}}})
                       {:user user}))
                   ["alice" nil]))))

#?(:clj (t/deftest match-fn-kept-4
          (t/is (= ((match-fn (? :var ?m (? :regex #"(.+)@(.+)"))
                              {:variable ?m :whole $}
                              {:schema :string})
                     "a@b")
                   {:variable ["a@b" "a" "b"] :whole ["a@b" "a" "b"]}))))

#?(:clj (t/deftest match-fn-kept-5
          (t/is (= ((match-fn {:email (? :var ?m (? :regex #"(.+)@(.+)"))}
                              ?m
                              {:schema {:email :string}})
                     {:email "a@b"})
                   ["a@b" "a" "b"]))))

#?(:clj (t/deftest match-fn-kept-6
          (t/is (= ((match-fn {:email (?m :default [])}
                              {:variable ?m :whole $}
                              {:schema {:email :string}})
                     {:email nil})
                   ((match-fn {:email (?m :default [])} {:variable ?m :whole $})
                     {:email nil})))))
