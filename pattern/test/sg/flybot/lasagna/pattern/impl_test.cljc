(ns sg.flybot.lasagna.pattern.impl-test
  (:require
    [clojure.test :as t :refer [deftest is]]
    [clojure.zip :as zip]
    #?(:cljs [sg.flybot.lasagna.pattern.impl :as impl :refer
              [->Unknown -bind -fapply apply-rules compile-failure
               compile-pattern core->matcher core-form-rewrite core-rule
               deeper-failure fail failure? list-rewrite map-rewrite match-fn
               matching-var-rewrite mcase mchain merge-vars mf mmap mnot mor
               mpred mseq msub mterm mval mvar mzcollect mzfilter mzfirst mzone
               mzoption mzrepeat mzsubseq nest-failure parse-matching-var
               restrict-vars rewrite-pattern rule rule-of set-rewrite
               structural-option-handlers* unknown? vapply var-option-handlers
               vmr wildcard zip-advance zipper?]]
       :default [sg.flybot.lasagna.pattern.impl :as impl :refer
                 [*eval-form* *resolve-sym* ->Unknown -bind -fapply apply-rules
                  compile-failure compile-pattern core->matcher
                  core-form-rewrite core-rule deeper-failure
                  default-rewrite-rules extended-var-rewrite fail failure?
                  list-rewrite map-rewrite match-fn matching-var-rewrite mcase
                  mchain merge-vars mf mmap mnot mor mpred mseq msub mterm mval
                  mvar mzcollect mzfilter mzfirst mzone mzoption mzrepeat
                  mzsubseq nest-failure parse-matching-var resolve-fn
                  restrict-vars rewrite-pattern rule rule-of set-rewrite
                  structural-option-handlers* unknown? vapply
                  var-option-handlers vmr wildcard zip-advance zipper?]])
    [sg.flybot.lasagna.pattern.schema :as schema]
    [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest MatchFailure-test
  ;; a failure passes through -fapply and -bind unchanged
  (is (like? [{:reason "r"} {:reason "r"}]
             [(-fapply (fail "r" :t 1) (fn [_] 999))
              (-bind (fail "r" :t 1) 'x 2)])))

(deftest deeper-failure-test
  ;; the failure that got further, the other one when one is nil
  (is (= ["b" "a" "a" "b"]
         (map #(:reason (apply deeper-failure %))
           [[nil (fail "b" :t 0)] [(fail "a" :t 0) nil]
            [(fail "a" :t 0 [] 2) (fail "b" :t 0 [] 1)]
            [(fail "a" :t 0 [] 1) (fail "b" :t 0 [] 2)]]))))

(deftest nest-failure-test
  (is (like? {:path [:outer :inner] :depth 2}
             (nest-failure (fail "r" :t 1 [:inner] 1) :outer))))

(deftest ValMatchResult-test
  ;; -fapply puts the result of f in :val, or returns the failure f returns
  (is (like? [{:val 4} failure?]
             [(-fapply (vmr 3) (fn [{:keys [val]}] (inc val)))
              (-fapply (vmr 3) (fn [_] (fail "r" :t 3)))]))
  ;; -bind adds a binding, keeps an equal one, and fails on a conflict
  (is (like? [{:vars {'a 4 'b 5}} {:vars {'a 4}}
              {:reason "binding conflict for 'a'"}]
             (map #(-bind (vmr 3 {'a 4}) %1 %2) '[b a a] [5 4 5])))
  ;; and with :opaque when either value is an Unknown
  (is (= [:opaque :opaque]
         (map #(:matcher-type (-bind (vmr 3 {'a %1}) 'a %2))
           [(->Unknown :e) 4]
           [4 (->Unknown :e)]))))

(deftest vapply-test (is (like? {:val 4} (vapply (vmr 3) inc))))

(deftest merge-vars-test
  (is (like? {:val 1 :vars {'a 1 'b 2}}
             (merge-vars (vmr 1 {'a 1}) (vmr 2 {'b 2}))))
  ;; other holds no vars
  (is (like? {:val 1 :vars {'a 1}} (merge-vars (vmr 1 {'a 1}) (vmr 2 nil))))
  ;; and the opaque values of other
  (is (= {[:a] 1 [:b] 2}
         (:opaque (merge-vars (assoc (vmr 1) :opaque {[:a] 1})
                              (assoc (vmr 2) :opaque {[:b] 2}))))))

(deftest matcher-test
  ;; made while *opaque* is bound, fails a test of a value it flags
  (is (like? [{:matcher-type :opaque :value :e} {:vars {'a 1}}]
             (map (binding [impl/*opaque* #{:e}] (mvar 'a (mval 1)))
               [(vmr :e) (vmr 1)])))
  ;; and binds an Unknown to each variable under it
  (is (= [{[] :e} [true true]]
         (let [r ((binding [impl/*opaque* #{:e}]
                    (mmap {:a (mvar 'a wildcard) :b (mvar 'b wildcard)}))
                   (vmr :e))]
           [(:opaque r) (map unknown? (vals (:vars r)))])))
  ;; a sub-matcher does not check its zipper, a vector here
  (is (like? {:val '(1)}
             ((binding [impl/*opaque* vector?] (mseq [(mzone (mval 1)) mterm]))
               (vmr '(1))))))

(deftest value-fn?-test
  (is (= [true false false] (map #'impl/value-matcher? [wildcard mterm inc])))
  (is (= [true true false false]
         (map #'impl/value-fn? [inc :k 'inc wildcard]))))

(deftest mpred-test
  (is (like? [{:val 4} {:reason "Predicate fail"}]
             (map (mpred even?) [(vmr 4) (vmr 3)]))))

(deftest mval-test
  (is (like? [{:val 3} failure?] (map (mval 3) [(vmr 3) (vmr 5)]))))

(deftest msub-test (is (like? {:val 4} ((msub inc) (vmr 3)))))

(deftest mf-test
  (is (like? {:val 5}
             ((mf (fn [{:keys [vars val]}] (+ val (vars 'a))))
               (vmr 3 {'a 2})))))

(deftest mvar-test
  (is (like? [{:val 4 :vars {'a 4}} failure?]
             (map (mvar 'a (mpred even?)) [(vmr 4) (vmr 3)])))
  ;; binds an Unknown when its child met an opaque value, not one met before
  (is (= '[{a false} {a true}]
         (map #(update (:vars %) 'a unknown?)
           (map (binding [impl/*opaque* #{:e}] (mvar 'a (mmap {:b (mmap {})})))
             [(assoc (vmr {:b {}}) :opaque {[:x] :e})
              (assoc (vmr {:b :e}) :opaque {[:x] :e})])))))

(deftest first-match-test
  ;; a match that met no opaque value, else the first match, else none
  (is (= [1 0 nil]
         (let [ms (binding [impl/*opaque* #{:e}]
                    [(mmap {:a (mmap {})}) (mmap {:b (mmap {})})])]
           (map #(first (#'impl/first-match ms (vmr %)))
             [{:a :e :b {}} {:a :e :b :e} {}]))))
  ;; the :opaque of the result holds only what its matcher met
  (is (= [0 {[:a] :e}]
         (let [[i r] (#'impl/first-match
                      [(binding [impl/*opaque* #{:e}] (mmap {:a (mmap {})}))]
                      (assoc (vmr {:a :e}) :opaque {[:x] 1}))]
           [i (:opaque r)])))
  ;; with no match, a test of an opaque value over another failure
  (is (= :opaque
         (let [ms (binding [impl/*opaque* #{:e}]
                    [(mmap {:b (mval 1)}) (mmap {:a (mval 1)})])]
           (:matcher-type (second
                            (#'impl/first-match ms (vmr {:a :e :b 2}))))))))

(deftest mor-test
  ;; the first success, or a failure when none succeeds
  (is (like? [{:val -1} {:val 2} failure?]
             (map (mor [(mpred neg?) (mpred even?)])
               [(vmr -1) (vmr 2) (vmr 3)])))
  ;; keeps the :opaque of mr
  (is (= {[:x] 1 [:a] :e}
         (:opaque ((binding [impl/*opaque* #{:e}] (mor [(mmap {:a (mmap {})})]))
                    (assoc (vmr {:a :e}) :opaque {[:x] 1})))))
  ;; no matchers: the mr unchanged
  (is (like? {:val 42} ((mor nil) (vmr 42)))))

(deftest mcase-test
  ;; binds the key of the first success to sym, or fails when none succeeds
  (is (like? [{:vars {'k :neg}} {:vars {'k :even}} failure?]
             (map (mcase [:neg (mpred neg?) :even (mpred even?)] 'k)
               [(vmr -1) (vmr 2) (vmr 3)])))
  ;; without sym, binds nothing
  (is (= {} (:vars ((mcase [:neg (mpred neg?)] nil) (vmr -1))))))

(deftest mnot-test
  (is (like? [{:val 4} failure?] (map (mnot (mval 3)) [(vmr 4) (vmr 3)])))
  ;; fails with :opaque when child tests an opaque value, or meets one
  (is (like? {:matcher-type :opaque}
             ((binding [impl/*opaque* #{:e}] (mnot (mmap {:a (mval 1)})))
               (vmr {:a :e}))))
  (is (like? {:matcher-type :opaque :path [:a]}
             ((binding [impl/*opaque* #{:e}] (mnot (mmap {:a (mmap {})})))
               (vmr {:a :e})))))

#?(:cljs nil
   :default (deftest mmap-test
              ;; on a map, keeps the keys it does not match
              (is (like? {:val {:a 4 :b 0} :vars {'a 4}}
                         ((mmap {:a (mvar 'a (mval 4))}) (vmr {:a 4 :b 0}))))
              ;; on an ILookup, holds only the keys it matched
              (is (= {:a 1}
                     (:val ((mmap {:a wildcard})
                             (vmr (reify
                                    clojure.lang.ILookup
                                      (valAt [_ k] (get {:a 1 :b 2} k))
                                      (valAt [_ k nf]
                                        (get {:a 1 :b 2} k nf))))))))
              ;; a key that fails gives a failure at its path
              (is (like? {:path [:a]} ((mmap {:a (mval 4)}) (vmr {:a 3}))))
              ;; fails on what is neither a map nor an ILookup, naming its type
              (is (like? {:reason "expected map, got nil"}
                         ((mmap {:a wildcard}) (vmr nil))))))

(deftest zipper?-test
  (is (= [true true true false false false]
         (map zipper?
           [(-> (zip/vector-zip [1 2])
                zip/down) [nil :end] [1 nil] [1 2] [1 2 3] '(1 nil)]))))

(deftest zip-advance-test
  ;; the next sibling, or an end marker that keeps the root
  (is (= 2
         (zip/node (zip-advance (-> (zip/vector-zip [1 2])
                                    zip/down)))))
  (is (= [[nil :end] [1]]
         (let [z (zip-advance (-> (zip/vector-zip [1])
                                  zip/down))]
           [z (::impl/zip-root (meta z))])))
  ;; each keeps its position
  (is (= [0 1 2]
         (map #'impl/index-of
           (take 3
                 (iterate zip-advance
                          (-> (zip/vector-zip [1 2])
                              zip/down)))))))

(deftest mzone-test
  ;; matches the element and advances, replacing an element child changed
  (is (like? [{:vars {'a 3}} [4 4] failure?]
             (let [z (-> (zip/vector-zip [3 4])
                         zip/down)]
               [((mzone (mvar 'a (mval 3))) (vmr z))
                (zip/root (:val ((mzone (msub inc)) (vmr z))))
                ((mzone (mval 4)) (vmr z))])))
  ;; fails at the end, and on a value that is not a zipper
  (is (like? [{:reason "unexpected end of sequence"} failure?]
             [((mzone wildcard) (vmr [nil :end]))
              ((mzone wildcard) (vmr '(1 2)))])))

(deftest remember-failures-test
  ;; runs again at another position or for another value of its variable
  (is (= [4 2]
         (let [runs (atom 0)
               nxt (#'impl/remember-failures
                    (mzone (mvar 'a (mpred (fn [_] (swap! runs inc) false)))))
               z (-> (zip/vector-zip [1 2])
                     zip/down)
               zmr (assoc (vmr z) :failures (volatile! {}))]
           (run! nxt
                 [zmr zmr (assoc zmr :val (zip-advance z))
                  (assoc zmr :vars '{b 1}) (assoc zmr :vars '{a nil})
                  (assoc zmr :vars '{a 1})])
           [@runs (count @(:failures zmr))]))))

(deftest expand-optionals-test
  ;; an optional takes the matchers after it as its continuation
  (is (= [2 1]
         (map (comp count #'impl/expand-optionals)
           [[(mzone wildcard) mterm]
            [(mzoption wildcard) (mzone wildcard) mterm]]))))

(deftest mzsubseq-test
  ;; binds the elements its matchers consumed
  (is (like? {:vars {'a [2 4]}}
             ((mseq [(mzsubseq (repeat 2 (mzone (mpred even?))) 'a)
                     (mzone (mpred odd?)) mterm])
               (vmr [2 4 7]))))
  ;; a failure holds the path into the element that failed
  (is (= [1 :a]
         (:path ((mseq [(mzsubseq [(mzone wildcard)
                                   (mzone (mmap {:a (mval 2)}))]
                                  nil)])
                  (vmr [1 {:a 3}]))))))

(deftest mzmissing-test
  ;; binds what child makes of nil and stays at its element, or fails there
  (is (= '[true {a 0} [1]]
         (let [z (-> (zip/vector-zip [3])
                     zip/down)
               m (#'impl/mzmissing
                  (mvar 'a (mchain [(msub (constantly 0)) (mpred even?)])))]
           [(= z (:val (m (vmr z)))) (:vars (m (vmr z)))
            (:path ((#'impl/mzmissing (mpred some?))
                     (vmr (zip-advance z))))]))))

(deftest mzoption-test
  ;; leaves the element to the matchers after it only when they need it
  (is (= '[{a 1 r []} {r 1}]
         (map #(:vars ((mseq [(mzoption (mvar 'a wildcard)) % mterm])
                        (vmr [1])))
           [(mzfilter any? {:sym 'r}) (mzone (mvar 'r wildcard))])))
  ;; with no element, missing matches nil
  (is (= '{a 0}
         (:vars ((mseq [(mzoption (mvar 'a wildcard)
                                  (mvar 'a (msub (constantly 0)))) mterm])
                  (vmr []))))))

(deftest zip-root*-test
  (is (= [[1] [1 2]]
         [(#'impl/zip-root* (with-meta [nil :end] {::impl/zip-root [1]}))
          (#'impl/zip-root*
           (-> (zip/vector-zip [1 2])
               zip/down))])))

(deftest like-test
  (is (= [{:a 2} ["b"] [{:k :a} {:k :b}]]
         (map #(#'impl/like {:a 1} %) [[[:a 2]] ["b"] [{:k :a} {:k :b}]]))))

(deftest mseq-test
  ;; a vector stays a vector, a list a list
  (is (= [true true]
         (let [m (mseq [(mzone wildcard) mterm])]
           [(vector? (:val (m (vmr [1])))) (list? (:val (m (vmr '(1)))))])))
  ;; a map entry gives a vector, a record a map
  (is (= [[:a 1] {:val 1 :vars {} :opaque nil :failures nil}]
         (map #(:val ((mseq [(mzone wildcard)]) (vmr %)))
           [(first {:a 1}) (vmr 1)])))
  ;; a seqable that is not a collection, such as a string, gives a seq
  (is (= [\a] (:val ((mseq [(mzone wildcard) mterm]) (vmr "a")))))
  ;; an empty seq
  (is (like? {:val []} ((mseq [mterm]) (vmr []))))
  ;; fails on what is not seqable, and when a matcher fails
  (is (like? [failure? failure?]
             [((mseq []) (vmr 3)) ((mseq [(mzone (mval 1))]) (vmr [2]))])))

(deftest mterm-test
  (is (like? [{:val [nil :end]} {:reason "expected end of sequence"}]
             (map mterm
               [(vmr [nil :end])
                (vmr (-> (zip/vector-zip [3])
                         zip/down))]))))

(deftest try-match-elements-test
  ;; stops at max-len, at an element child refuses, or at the end
  (is (= [[[2] [2 4]] [[2 4] [2 4 5]]]
         (let [zmr (vmr (-> (zip/vector-zip [2 4 5])
                            zip/down))]
           (map #(let [[items positions]
                         (#'impl/try-match-elements (mpred even?) zmr %)]
                   [items (map zip/node positions)])
             [1 nil]))))
  (is (= [1 2]
         (first (#'impl/try-match-elements
                 wildcard
                 (vmr (-> (zip/vector-zip [1 2])
                          zip/down))
                 nil))))
  ;; with the opaque values of each element, at its position
  (is (= {1 {[2] :e}}
         (last (#'impl/try-match-elements
                (binding [impl/*opaque* #{:e}] (mmap {}))
                (vmr (-> (zip/vector-zip [0 {} :e])
                         zip/down
                         zip/right))
                nil)))))

(deftest try-lengths-test
  ;; the first length after which the rest matches, its items bound to sym
  (is (like? [{:vars {'a [1 2]}} failure?]
             (let [zmr (vmr (-> (zip/vector-zip [1 2 3])
                                zip/down))
                   nxt (mzsubseq [(mzone (mval 3)) mterm] nil)
                   found (#'impl/try-match-elements wildcard zmr nil)]
               [(#'impl/try-lengths zmr found [0 1 2] nxt 'a)
                (#'impl/try-lengths zmr found [0 1] nxt 'a)])))
  ;; binds an Unknown when one of those items holds an opaque value
  (is (= [true {[1] :e}]
         (let [zmr (vmr (-> (zip/vector-zip [1 2 3])
                            zip/down))
               nxt (mzsubseq [(mzone (mval 3)) mterm] nil)
               found (assoc (#'impl/try-match-elements wildcard zmr nil)
                       2 {1 {[1] :e}})
               r (#'impl/try-lengths zmr found [2] nxt 'a)]
           [(unknown? ((:vars r) 'a)) (:opaque r)]))))

(deftest mzrepeat-test
  ;; without :max-len, exactly min-len elements
  (is (like? {:vars {'a [2 4]}}
             ((mseq [(mzrepeat (mpred even?) 2 {:sym 'a}) mterm]) (vmr [2 4]))))
  ;; with :max-len, fewer than min-len elements fail
  (is (like? failure?
             ((mseq [(mzrepeat (mpred even?) 2 {:max-len nil}) mterm])
               (vmr [2 3]))))
  ;; ?_* at the end does not visit what is left, so a lazy sequence stays lazy
  (is
    (=
      '[{x [0 1 2]} true]
      (let [made (atom 0)
            lazy (fn from [n]
                   (lazy-seq (swap! made inc)
                             (when (< n 100) (cons n (from (inc n))))))
            r ((core->matcher '(?
                                :seq
                                (? :repeat (? :any) :min 0 :max 3 :as x :greedy)
                                (? :repeat (? :any) :min 0 :max nil)
                                (? :term)))
                (vmr (lazy 0)))]
        [(:vars r) (< @made 10)])))
  ;; nor meets an opaque value there
  (is
    (nil?
      (:opaque
        ((binding [impl/*opaque* #{:e}]
           (core->matcher
             '(? :seq (? :any) (? :repeat (? :any) :min 0 :max nil) (? :term))))
          (vmr [1 :e])))))
  ;; lazy takes as few elements as it can, greedy as many
  (is (= '[{a () r [1 2]} {a (1 2) r []}]
         (map #(:vars
                 ((mseq [(mzrepeat wildcard 0 {:max-len nil :sym 'a :greedy? %})
                         (mzfilter any? {:sym 'r})])
                   (vmr [1 2])))
           [false true]))))

#?(:cljs nil
   :default (deftest mzrepeat-test-2
              (is (= {:matcher-type :opaque :path [1] :value {:error 1}}
                     (select-keys ((compile-pattern '[(?_ :skip 1) :x]
                                                    {:opaque :error})
                                    (vmr [:a {:error 1}]))
                                  [:matcher-type :path :value])))
              (is (= {:matcher-type :opaque :path [3] :value {:error 1}}
                     (select-keys ((compile-pattern '[?b ?b*! :x ?_*]
                                                    {:opaque :error})
                                    (vmr [:k :m :x {:error 1}]))
                                  [:matcher-type :path :value])))
              (is (= {:matcher-type :opaque :path [1] :value {:error 1}}
                     (select-keys ((compile-pattern '[?_* (?a+ :when keyword?)]
                                                    {:opaque :error})
                                    (vmr [1 {:error 1}]))
                                  [:matcher-type :path :value])))))

(deftest mzfilter-test
  (is (like? {:vars '{evens [2 4]}}
             ((mseq [(mzfilter even? {:sym 'evens})]) (vmr [1 2 3 4]))))
  ;; binds an Unknown when an element is an opaque value
  (is (= [true {[1] :e}]
         (let [r ((binding [impl/*opaque* #{:e}]
                    (mseq [(mzfilter even? {:sym 'evens})]))
                   (vmr [2 :e]))]
           [(unknown? ((:vars r) 'evens)) (:opaque r)]))))

(deftest mzfirst-test
  ;; the first element pred accepts, or a failure when none does
  (is (like? [{:val 4 :vars '{e 4}} failure?]
             [((mseq [(mzfirst even? {:sym 'e})]) (vmr [1 4 6]))
              ((mseq [(mzfirst neg? {})]) (vmr [1]))]))
  ;; fails with :opaque at an opaque value before that element
  (is (like? {:matcher-type :opaque :path [1]}
             ((binding [impl/*opaque* #{:e}] (mseq [(mzfirst even? {})]))
               (vmr [1 :e 2])))))

(deftest mzcollect-test
  ;; collects the elements pred accepts up to the first it refuses, at least min-len
  (is (like? [{:vars {'a [2 4]}} {:vars {'a [2]}}
              {:reason "element doesn't match"} failure?]
             (map #((mzcollect even? 'a 1) (vmr %))
               [(-> (zip/vector-zip [2 4])
                    zip/down)
                (-> (zip/vector-zip [2 3])
                    zip/down)
                (-> (zip/vector-zip [3])
                    zip/down) [nil :end]]))))

(deftest mchain-test
  ;; feeds each matcher's result to the next, stops at a failure
  (is (like? [{:val 2} failure?]
             (map (mchain [(msub inc) (mpred even?)]) [(vmr 1) (vmr 2)]))))

#?(:cljs nil
   :default
     (deftest resolve-fn-test
       ;; a function as is
       (is (= odd? (resolve-fn odd?)))
       ;; a symbol, through the resolver, which may return a var or a value
       (is (true? ((resolve-fn 'odd?) 3)))
       (is (true? (binding [*resolve-sym* (constantly #'odd?)]
                    ((resolve-fn 'x) 3))))
       ;; a symbol that does not resolve, or not to a function
       (is (like? {:error/message "Cannot resolve symbol"}
                  (thrown (fn []
                            (binding [*resolve-sym* (constantly nil)]
                              (resolve-fn 'x))))))
       (is (like? {:error/message "Symbol does not resolve to a function"}
                  (thrown (fn []
                            (binding [*resolve-sym* (constantly 42)]
                              (resolve-fn 'x))))))
       ;; a fn form, through the evaluator
       (is (true? ((resolve-fn '(fn [x] (odd? x))) 3)))
       (is (like? {:error/message "Form did not evaluate to a function"}
                  (thrown (fn []
                            (binding [*eval-form* (constantly 42)]
                              (resolve-fn '(fn [] 42)))))))
       ;; anything else
       (is (like? {:error/message "Expected function, symbol, or fn form"}
                  (thrown (fn [] (resolve-fn 42)))))))

(deftest defmatcher-test
  ;; made while *opaque* is bound, it records an opaque value
  (is (like? {:opaque {[] 1}}
             ((binding [impl/*opaque* #{1}] (core->matcher '(? :any)))
               (vmr 1)))))

(deftest check-data-test
  ;; keys and patterns must alternate
  (is (like? {:error/data {:pairs [:a]}}
             (thrown (fn [] (core->matcher '(? :map :a))))))
  ;; a key must not hold a variable
  (is (like? {:error/message "Key holds a variable"}
             (thrown (fn []
                       (core->matcher '(? :map [nil {:name ?n}] (? :any)))))))
  ;; a key is there once, and its pattern matches a value
  (is (like? {:error/message "A key of (? :map ...) is there twice"}
             (thrown (fn []
                       (core->matcher '(? :map :a (? :val 1) :a (? :val 2)))))))
  (is (like? {:error/data {:key :a}}
             (thrown (fn []
                       (core->matcher '(? :map :a (? :repeat (? :any)))))))))

(deftest repeat-options-test
  ;; an unknown option, one with no value, one there twice, and wrong values
  (is (like? {:error/data {:option :mx}}
             (thrown (fn [] (#'impl/repeat-options [:mx 3])))))
  (is (like? {:error/data {:option :min}}
             (thrown (fn [] (#'impl/repeat-options [:min])))))
  (is (like? {:error/message ":repeat option :min is there twice"}
             (thrown (fn [] (#'impl/repeat-options [:min 1 :min 2])))))
  (is (like? {:error/data {:min "a"}}
             (thrown (fn [] (#'impl/repeat-options [:min "a"])))))
  (is (like? {:error/data {:min 3 :max 1}}
             (thrown (fn [] (#'impl/repeat-options [:min 3 :max 1])))))
  (is (like? {:error/data {:as "x"}}
             (thrown (fn [] (#'impl/repeat-options [:as "x"]))))))

(deftest repeat-options-test-2
  (is (like? {:error/data {:vars '[x]}}
             (thrown (fn []
                       (core->matcher '(? :repeat (? :var x (? :any)))))))))

(deftest repeat-options-test-3
  ;; keys and patterns must alternate
  (is
    (like?
      {:error/message
         "Invalid :case arguments. Expected: (? :case [<sym>] <key> <matcher>...)"}
      (thrown (fn [] (core->matcher '(? :case :a (? :any) :b))))))
  ;; a key must not hold a variable
  (is (like? {:error/message "Key holds a variable"}
             (thrown (fn [] (core->matcher '(? :case [?k] (? :any))))))))

(deftest repeat-options-test-4
  ;; applies f to the value, after the matcher when there is one
  (is (like? [{:val 2} failure?]
             (map #((core->matcher %) (vmr 1))
               [(list '? :sub inc) (list '? :sub '(? :val 2) inc)]))))

(deftest repeat-options-test-5
  ;; the result of f, or a failure when f gives a reduced reason
  (is (like?
        [{:val 2} {:reason "negative"}]
        (map (core->matcher
               (list '? :update #(if (neg? %) (reduced "negative") (inc %))))
          [(vmr 1) (vmr -1)]))))

#?(:cljs nil
   :default (deftest repeat-options-test-6
              ;; the match and its groups, in a vector
              (is (= [["ab" "b"] ["ab"]]
                     (map #(:val ((core->matcher (list '? :regex %))
                                   (vmr "ab")))
                       [#"a(b)" #"ab"])))
              ;; fails on a string it does not match, and on a value that is not a string
              (is (like? [{:reason "regex a did not match"}
                          {:reason "expected string for regex match, got nil"}]
                         (map (core->matcher (list '? :regex #"a"))
                           [(vmr "b") (vmr nil)])))))

(deftest check-matcher-args-test
  ;; arguments the spec does not parse
  (is (like? {:error/data {:matcher-type :val :expected "(? :val <value>)"}}
             (thrown (fn [] (core->matcher '(? :val))))))
  ;; an argument the spec leaves
  (is (like? {:error/data {:matcher-type :val}}
             (thrown (fn [] (core->matcher '(? :val 1 2)))))))

(deftest rule-of-test
  ;; the rule's value, or nil when it does not match
  (is (= [true nil]
         [(fn? (rule-of core-rule '(? :val 1))) (rule-of core-rule '(1 2))])))

(deftest walk-patterns-test
  ;; f gets the patterns, and not the data beside them
  (is (= '[{:a p} [p p] (? :or p p) (p :default 1) (fn [x] x) (?)]
         (map #(#'impl/walk-patterns (constantly 'p) %)
           '[{:a 1} [1 2] (? :or 1 2) (?x :default 1) (fn [x] x) (?)])))
  ;; each form says which of its arguments are patterns
  (is (= '[(? :val 1) (? :pred f) (? :regex r) (? :update f) (? :map :a p :b p)
           (? :repeat p :min 2) (? :filter f p) (? :first f p) (? :sub f)
           (? :sub p f) (? :case :a p :b p) (? :case p :a p :b p)]
         (map #(#'impl/walk-patterns (constantly 'p) %)
           '[(? :val 1) (? :pred f) (? :regex r) (? :update f)
             (? :map :a 1 :b 2) (? :repeat 1 :min 2) (? :filter f x)
             (? :first f x) (? :sub f) (? :sub 1 f) (? :case :a 1 :b 2)
             (? :case t :a 1 :b 2)]))))

(deftest rewrite-pattern-test
  ;; rewrites bottom-up, keeps map keys and fn forms as they are
  (is (= '{?k [(? :var v (? :any)) (fn [?x] ?x)]}
         (rewrite-pattern '{?k [?v (fn [?x] ?x)]} [matching-var-rewrite]))))

(deftest wrap-map-value-test
  (is (= '[(? :any) (? :val 5)] (map #'impl/wrap-map-value ['(? :any) 5]))))

(deftest map-rewrite-test
  ;; nil for anything else, a record included
  (is (= [nil nil] [(map-rewrite [1]) (map-rewrite (vmr 1))])))

(deftest subseq-pattern?-test
  (is (= [true false false]
         (map (comp boolean #'impl/subseq-pattern?)
           '[(? :one (? :any)) (? :any) 1]))))

(deftest wrap-seq-element-test
  (is (= '[(? :one (? :any)) (? :one (? :any)) (? :one (? :val 3))]
         (map #'impl/wrap-seq-element '[(? :one (? :any)) (? :any) 3]))))

(deftest list-rewrite-test
  (is (like? {:error/data {:form '(? or 1 2)}}
             (thrown (fn [] (list-rewrite '(? or 1 2)))))))

(deftest core-form-rewrite-test
  ;; a plain value where the form takes a pattern, a pattern and a symbol as they are
  (is (= '[(? :or (? :val 1) (? :val nil) (? :any) even?) (? :not (? :val "a"))
           (? :var x (? :val 1))]
         (map core-form-rewrite
           ['(? :or 1 nil (? :any) even?) '(? :not "a") '(? :var x 1)])))
  ;; ?x where it takes a symbol
  (is (= '[(? :var x (? :any)) (? :case t :a (? :val 1) :b (? :any))]
         (map #(core-form-rewrite (rewrite-pattern % [matching-var-rewrite]))
           '[(? :var ?x (? :any)) (? :case ?t :a 1 :b (? :any))])))
  ;; :case without a symbol, and one that lacks a pattern, which fails to compile
  (is (= '[(? :case :a (? :val 1)) (? :case t :a (? :val 1) :b)]
         (map core-form-rewrite '[(? :case :a 1) (? :case t :a 1 :b)])))
  ;; a variable that is no name
  (is (like? {:error/message ":var needs a name, such as ?x"}
             (thrown (fn []
                       (rewrite-pattern '(? :var ?_ 1)
                                        [matching-var-rewrite
                                         core-form-rewrite])))))
  ;; nil when there is nothing to rewrite, and for another form
  (is (= [nil nil nil nil]
         (map core-form-rewrite '[(? :or (? :any)) (? :any) (? :val 1) [1]]))))

(deftest set-rewrite-test
  (is (like? {:error/data {:set #{1}}} (thrown (fn [] (set-rewrite #{1}))))))

(deftest parse-matching-var-test
  (is (= '[{:sym ?x :quantifier :optional :greedy? false}
           {:sym ?x :quantifier :one-or-more :greedy? false}
           {:sym nil :quantifier :zero-or-more :greedy? true}]
         (map parse-matching-var '[?x? ?x+ ?_*!])))
  ;; nil without a quantifier or a ? prefix
  (is (= [nil nil nil] (map parse-matching-var '[?x x* 1]))))

(deftest matching-var-rewrite-test
  ;; ?x binds, ?_ does not
  (is (= '[(? :var x (? :any)) (? :any)] (map matching-var-rewrite '[?x ?_])))
  (is (= '[(? :optional (? :var x (? :any))) (? :optional (? :any))]
         (map matching-var-rewrite '[?x? ?_?])))
  ;; ?x+ needs one element, ?x*! none and is greedy, ?_* binds nothing
  (is (= '[(? :repeat (? :any) :min 1 :max nil :as x)
           (? :repeat (? :any) :min 0 :max nil :as x :greedy)
           (? :repeat (? :any) :min 0 :max nil)]
         (map matching-var-rewrite '[?x+ ?x*! ?_*])))
  ;; a ? alone, and a name with a forbidden character
  (is (like? {:error/message "? is not a variable"}
             (thrown (fn [] (matching-var-rewrite '?)))))
  (is (like? {:error/message "?a!b is not a variable"}
             (thrown (fn [] (matching-var-rewrite '?a!b))))))

(deftest register-var-option!-test
  ;; :default replaces nil only
  (is (like? [{:val 42} {:val 5}]
             (map (core->matcher ((@var-option-handlers :default) 42))
               [(vmr nil) (vmr 5)])))
  (is (like? {:error/message ":default holds a variable"}
             (thrown (fn [] ((@var-option-handlers :default) '[?y]))))))

(deftest check-count-test
  (is (= '(? :repeat (? :any) :min 1 :max 3 :as x :greedy)
         ((@structural-option-handlers* :take)
           3
           {:inner '(? :any) :var-sym 'x :min-len 1})))
  ;; what does not go with them
  (is (like? {:error/data {:option :take :value "3"}}
             (thrown (fn []
                       ((@structural-option-handlers* :take)
                         "3"
                         {:inner '(? :any)})))))
  (is (like? {:error/data {:option :take}}
             (thrown
               (fn []
                 ((@structural-option-handlers* :take) 3 {:optional? true})))))
  (is (like? {:error/message ":take on ?x+ needs at least 1, got 0"}
             (thrown (fn []
                       ((@structural-option-handlers* :take) 0 {:min-len 1})))))
  (is (like? {:error/data {:option :skip}}
             (thrown
               (fn []
                 ((@structural-option-handlers* :skip) 3 {:var-sym 'x}))))))

(deftest apply-chain-options-test
  ;; the sugar a handler returns, rewritten
  (is (= '(? :-> (? :any) (? :seq (? :one (? :var a (? :any))) (? :term)))
         (with-redefs [var-option-handlers (atom {:matches identity})]
           (#'impl/apply-chain-options '(? :any) [[:matches '[?a]]])))))

(deftest var-option-pairs-test
  (is (like? {:error/message "Unknown variable option :whne"}
             (thrown (fn [] (#'impl/var-option-pairs [:whne 'pos?])))))
  (is (like? {:error/message "Variable option :when has no value"}
             (thrown (fn [] (#'impl/var-option-pairs [:take 2 :when]))))))

(deftest parse-var-context-test
  ;; a variable, ?_ binding nothing
  (is (= '[{:var-sym x :inner (? :any)} {:inner (? :any)}
           {:var-sym x :inner (? :any) :optional? true}
           {:var-sym x :inner (? :any) :min-len 1 :max-len nil :greedy? true}]
         (map #'impl/parse-var-context '[?x ?_ ?x? ?x+!])))
  ;; nil for anything else
  (is (= [nil nil nil]
         (map #'impl/parse-var-context
           '[(? :map) (? :optional (? :val 1)) foo]))))

#?(:cljs nil
   :default
     (deftest extended-var-rewrite-test
       ;; on ?x?, ?x* and with :take, they apply to each element
       (is (=
             '[(? :optional (? :var a (? :-> (? :any) (? :pred odd?))))
               (? :repeat (? :-> (? :any) (? :pred odd?)) :min 1 :max nil :as a)
               (?
                :repeat
                (? :-> (? :any) (? :pred odd?))
                :min
                0
                :max
                3
                :as
                a
                :greedy)]
             (map extended-var-rewrite
               '[(?a? :when odd?) (?a+ :when odd?) (?a* :when odd? :take 3)])))
       ;; ?x? with a :default: with no element, the options before it do not run
       (is (like? [{:val [] :vars {'a 2}} failure?]
                  (map #((compile-pattern %) (vmr []))
                    '[[(?a? :when odd? :default 2)]
                      [(?a? :default 2 :when odd?)]])))
       (is (like? {:error/data {:options [[:take 1] [:take 2]]}}
                  (thrown (fn []
                            (extended-var-rewrite '(?_* :take 1 :take 2))))))
       ;; nil for what is not a var form
       (is (= [nil nil] (map extended-var-rewrite '[?x (foo bar)])))))

#?(:cljs nil
   :default
     (deftest extended-var-rewrite-test-2
       (is (= '[inc 1] ((rule ((?f :when symbol?) ?x) [?f ?x]) '(inc 1))))
       (is (= '(?
                :seq
                (? :one (? :var x (? :-> (? :any) (? :pred odd?))))
                (? :one (? :var y (? :any)))
                (? :term))
              (rewrite-pattern '((?x :when odd?) ?y) default-rewrite-rules)))
       (is (= '{x 3}
              (:vars ((compile-pattern '((?x :when odd?) :default 5))
                       (vmr '(3 :default 5))))))))

(deftest core->matcher-test
  ;; compiles nested core patterns, keeps literals such as map keys
  (is (like? {:vars {'x 5}}
             ((core->matcher '(? :map :a (? :var x (? :any)))) (vmr {:a 5})))))

(deftest limit-steps-test
  (is (= [false 0]
         (let [m (compile-pattern '(? :or [?a ?r*]) {:max-steps 5})
               r ((mor [m wildcard]) (vmr (vec (range 2000))))]
           [(failure? r) (count (:vars r))])))
  (is (= [false {}]
         (let [m (compile-pattern '(? :or [?a ?r*] [?a]) {:max-steps 5})
               r ((compile-pattern (list '? :or m '(? :any)))
                   (vmr (vec (range 40))))]
           [(failure? r) (:vars r)])))
  (is (= [false '{k :other}]
         (let [m (compile-pattern '(? :or [?a ?r*] [?a]) {:max-steps 5})
               r ((compile-pattern (list '? :case 'k :small m :other '(? :any)))
                   (vmr (vec (range 40))))]
           [(failure? r) (:vars r)]))))

#?(:cljs nil
   :default
     (deftest compile-pattern-test
       ;; rewrites with the default rules, then compiles
       (is (like? {:vars {'n "A" 't :a 'more [:b]}}
                  ((compile-pattern '{:user {:name ?n} :tags [?t ?more*]})
                    (vmr {:user {:name "A"} :tags [:a :b]}))))
       ;; data in a form stays as written: a default, a value and a :case key
       (is (= '[{x []} {x {:b #{1}}} {x {:b [1]}} {k {:b 1}}]
              (map (fn [[p v]] (:vars ((compile-pattern p) (vmr v))))
                '[[{:a (?x :default [])} {}] [{:a (?x :default {:b #{1}})} {}]
                  [(? :var x (? :val {:b [1]})) {:b [1]}]
                  [(? :case k {:b 1} (? :any)) 1]])))
       ;; :rules run before the default rules
       (is (like? {:vars {'n "hello"}}
                  ((compile-pattern
                     '(not-nil ?n)
                     {:rules [(fn [x]
                                (when (and (seq? x) (= 'not-nil (first x)))
                                  (list (second x) :when some?)))]})
                    (vmr "hello"))))
       ;; :only replaces the default rules
       (is (like? {:val 42}
                  ((compile-pattern 'foo
                                    {:only [(fn [x]
                                              (when (= x 'foo) '(? :val 42)))]})
                    (vmr 42))))
       ;; :resolve resolves the symbols of the pattern
       (is (like? {:val 11}
                  ((compile-pattern '(? :pred big?)
                                    {:resolve {'big? #(> % 10)}})
                    (vmr 11))))
       ;; :schema trims the result
       (is (= [{:name "A"} '{n "A"}]
              ((juxt :val :vars)
                ((compile-pattern '{:name ?n} {:schema {:name :string}})
                  (vmr {:name "A" :age 30})))))
       ;; a list pattern on a map gives a vector when :default replaces an entry
       (is (= '[[0] {x 0}]
              ((juxt :val :vars)
                ((compile-pattern '[(?x :default 0) ?_*]
                                  {:schema (schema/union-of
                                             [{:a :number}
                                              (schema/seq-of
                                                (schema/union-of
                                                  [:number {:a :number}]))])})
                  (vmr {:a 1})))))
       ;; the function of a :sub meets what its pattern reads of a lookup
       (is (= {:a 1}
              (let [schema (schema/union-of [:string
                                             (schema/info {:type :map
                                                           :child-schema
                                                             (constantly
                                                               :number)})])
                    lookup (reify
                             clojure.lang.ILookup
                               (valAt [_ _] 1)
                               (valAt [_ _ _] 1))]
                (:val ((compile-pattern
                         (list '? :sub '(? :map :a (? :any)) identity)
                         {:schema schema})
                        (vmr lookup))))))
       ;; an invalid pattern fails with :schema for an undeclared key, else :pattern
       (is (= [:schema :pattern]
              (map #(:matcher-type
                      ((compile-pattern % {:schema {:name :string}}) (vmr {})))
                ['{:age ?a} '[?n]])))
       ;; :max-steps stops a match that tries too many lengths, under :not too
       (is (= ["The match takes too many steps" "The match takes too many steps"
               "Predicate fail"]
              (map #(:reason ((compile-pattern % {:max-steps 60})
                               (vmr (range 40))))
                '[[?a ?r*] (? :not [?a ?r*]) [?a ?_ :end]])))
       ;; a literal is no pattern on its own
       (is (= ["Not a pattern: nil" "Not a pattern: \"a\""]
              (map #(:reason (compile-failure (compile-pattern %))) [nil "a"])))
       ;; a variable bound twice: a difference in :pw, which no place declares, does
       ;; not show, one in :n does
       (is (= '[{x {:n 1}} nil]
              (let [m (compile-pattern '{:a ?x :b ?x}
                                       {:schema {:a {:n :number}
                                                 :b {:n :number}}})]
                (map #(:vars (m (vmr %)))
                  [{:a {:n 1 :pw "s"} :b {:n 1 :pw "t"}}
                   {:a {:n 1} :b {:n 2}}]))))
       ;; a variable is trimmed by the schema of the place that bound it
       (is (= '[{u {:name "ann"}} {u {:name "ann" :secret "pw"}}]
              (let [m (compile-pattern
                        '(? :or {:member {:u ?u}} {:admin {:u ?u}})
                        {:schema {:member {:u {:name :string}}
                                  :admin {:u {:name :string
                                              :secret :string}}}})]
                (map #(:vars (m (vmr {% {:u {:name "ann" :secret "pw"}}})))
                  [:member :admin]))))
       ;; :opaque records a value it flags by its path, and binds an Unknown to
       ;; each variable under it
       (is (= [[{:error 1} {:a 2}] '{x true y 2} {[0] {:error 1}}]
              (let [r ((compile-pattern '[{:a {:b ?x}} {:a ?y}]
                                        {:opaque :error})
                        (vmr [{:error 1} {:a 2}]))]
                [(:val r) (update (:vars r) 'x unknown?) (:opaque r)])))
       ;; also when the schema trims the value before the match
       (is (= {[1] {:error 1}}
              (:opaque ((compile-pattern '[?x ?more*]
                                         {:schema (schema/info
                                                    {:type :seq
                                                     :positional? true
                                                     :child-schema {0 :number
                                                                    1 :string}})
                                          :opaque :error})
                         (vmr [1 {:error 1}])))))))

#?(:clj (deftest compile-pattern-test-2
          (is (= [:match []]
                 (let [m (compile-pattern (vec (repeat 20000 '?_?)))]
                   (try (let [r (m (vmr []))]
                          (if (failure? r)
                            [:failure (:matcher-type r)]
                            [:match (:val r)]))
                        (catch Throwable t [:thrown (.getName (class t))])))))
          (is (= [:match []]
                 (let [m (compile-pattern (vec (repeat 20000 '?_*)))]
                   (try (let [r (m (vmr []))]
                          (if (failure? r)
                            [:failure (:matcher-type r)]
                            [:match (:val r)]))
                        (catch Throwable t [:thrown (.getName (class t))])))))
          (is (= [:thrown "java.lang.StackOverflowError" "boom"]
                 (try (let [r ((compile-pattern
                                 {:a (list '?
                                           :pred
                                           (fn [_]
                                             (throw (StackOverflowError.
                                                      "boom"))))})
                                (vmr {:a 1}))]
                        (if (failure? r)
                          [:failure (:matcher-type r)]
                          [:match (:val r)]))
                      (catch Throwable t
                        [:thrown (.getName (class t)) (ex-message t)]))))))

(deftest compile-failure-test
  (is (= [nil :schema]
         (map #(:matcher-type (compile-failure
                                (compile-pattern % {:schema {:a :string}})))
           ['{:a ?a} '{:b ?b}]))))

(deftest restrict-vars-test
  ;; with the schemas the match recorded
  (is (= '{all [{:id 1}]}
         (let [result ((compile-pattern '{:posts ?all}
                                        {:schema {:posts (schema/seq-of
                                                           {:id :number})}})
                        (vmr {:posts []}))]
           (restrict-vars '{all [{:id 1 :views 10}]} result)))))

(deftest rule-test
  (is (= '(+ 5 5) ((rule (* 2 ?x) (+ ?x ?x)) '(* 2 5))))
  (is (nil? ((rule (* 2 ?x) (+ ?x ?x)) '(* 3 5)))))

(deftest apply-rules-test
  ;; bottom-up, the first rule that matches a node wins
  (is (= '(+ y y)
         (apply-rules [(rule (* 2 ?x) (+ ?x ?x)) (rule (+ 0 ?x) ?x)]
                      '(+ 0 (* 2 y))))))

(deftest apply-rules-test-2
  (is (= [false 1] (apply-rules [(rule (id ?x) ?x)] '[(id false) (id 1)])))
  (is (false? (apply-rules [(rule (and ?x false) false)] '(and a false))))
  (is (= [false 1]
         (rewrite-pattern '[(never ?x) 1] [(rule (never ?x) false)]))))

#?(:cljs nil
   :default
     (deftest match-fn-test
       ;; binds $ to the matched value, here trimmed by the schema
       (is (= [{:a 1} 1]
              ((match-fn {:a ?x} [$ ?x] {:schema {:a :number}}) {:a 1 :b 2})))
       ;; a condition on a map gets only what the schema declares, and a default may replace a map
       (is (= {:a 1}
              ((match-fn (?x :when #(= {:a 1} %)) ?x {:schema {:a :number}})
                {:a 1 :b 2})))
       (is (= {:a 0 :b 0}
              ((match-fn {:m (?m :default {:a 0 :b 0})}
                         ?m
                         {:schema {:m {:a :number}}})
                {:m nil})))
       ;; a quantified var binds under its name
       (is (= [1 [3 4]] ((match-fn [?a ?_ ?rest*] [?a ?rest]) [1 2 3 4])))
       ;; a failure as is
       (is (like? failure? ((match-fn {:a ?a} ?a) "not a map")))))

(deftest match-fn-test-2
  (is (= 10 (let [vars 10] ((match-fn [?_ ?_] vars) [1 2]))))
  (is (= [10 1] (let [vars 10] ((match-fn {:a ?a} [vars ?a]) {:a 1}))))
  (is (= [3 2] ((match-fn [?x ?y] ((match-fn [?x] [?x ?y]) [3])) [1 2]))))

#?(:clj (t/deftest mchain-kept-1
          (t/is (= ((match-fn [(?_* :default 0)] $) [nil 1 nil]) [0 1 0]))))

#?(:clj (t/deftest mchain-kept-2
          (t/is (= ((match-fn [(?a* :default 0)] [$ ?a]) [1 nil 3])
                   [[1 0 3] '(1 0 3)]))))

#?(:clj (t/deftest mchain-kept-3
          (t/is (= ((match-fn [?a* (? :regex #"k(.)")] $) [1 "kv"])
                   [1 ["kv" "v"]]))))
