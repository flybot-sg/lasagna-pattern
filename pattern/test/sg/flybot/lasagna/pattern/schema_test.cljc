(ns sg.flybot.lasagna.pattern.schema-test
  (:require
    [clojure.test :refer [deftest is]]
    #?(:clj [sg.flybot.lasagna.pattern.schema :as schema :refer
             [all-of any-key-error by-value? check-pattern! filter-by-schema
              form get-schema-info hides? info key-problem narrow same-declared?
              seq-of tagged-info union-of with-key with-other-keys
              wrap-with-schema-filter]]
       :cljr [sg.flybot.lasagna.pattern.schema :as schema :refer
              [any-key-error by-value? check-pattern! form get-schema-info
               hides? info key-problem narrow same-declared? seq-of tagged-info
               union-of with-key with-other-keys wrap-with-schema-filter]]
       :cljs [sg.flybot.lasagna.pattern.schema :as schema :refer
              [any-key-error by-value? form get-schema-info hides? info
               key-problem narrow same-declared? seq-of tagged-info union-of
               with-key with-other-keys wrap-with-schema-filter]])
    [sg.flybot.lasagna.testing :refer [like? thrown]]))

(defn- tuple
  [& ss]
  (info {:type :seq :positional? true :child-schema #(get (vec ss) %)}))

(deftest get-schema-info-test
  ;; an info as is, a leaf, a plain map
  (is (true? (let [i (info {:type :seq})] (identical? i (get-schema-info i)))))
  (is (like? {:type :number} (get-schema-info :number)))
  (is (= [:map #{:a} :number nil]
         (let [{:keys [type valid-keys child-schema]} (get-schema-info
                                                        {:a :number})]
           [type valid-keys (:type (child-schema :a)) (child-schema :b)])))
  ;; anything else throws, at any depth of a plain map
  (is
    (like?
      {:error/message
         "Not a schema. For Malli, use pm/schema (sg.flybot.lasagna.pattern.malli/schema)."}
      (thrown (fn [] (get-schema-info [:number])))))
  (is (like? {:error/message #"Not a schema at \[:a :b\].*"}
             (thrown (fn [] (get-schema-info {:a {:b [:or :string]}})))))
  (is (like? {:error/message #"Not a schema.*"}
             (thrown (fn [] (get-schema-info :strnig))))))

(deftest seq-of-test
  (is (= {:a :s :b {:c :number :d [{:e :any}] :f :seq}}
         (form {:a (info {:type :seq :form :s})
                :b
                  {:c :number :d (seq-of {:e :any}) :f (info {:type :seq})}}))))

(deftest kind-test
  (is (= [:map :seq :leaf]
         (map #(#'schema/kind {:type %}) [:map :seq :string]))))

(deftest key-problem-test
  (is (= ["bad" {::schema/undeclared nil} nil]
         (map #(key-problem {:valid-keys #{:a :x}
                             :key-error (fn [k] (when (= :x k) "bad"))}
                            %)
           [:x :b :a])))
  ;; nil and false are keys too
  (is (= [nil nil {::schema/undeclared nil}]
         (map #(key-problem {:valid-keys #{nil false}} %) [nil false :a]))))

(deftest with-key-test
  (is (= ["Key :a" "Key 1" "Key" "Key"]
         (map #(with-key "Key" %) [:a 1 {:pw "s"} "s"]))))

(deftest elements-test
  ;; each position of a tuple, the element of a seq, or anything
  (is (= [[:a :b] [:c] [:any]]
         (map #'schema/elements
           [{:positional? true :child-schema #(get [:a :b] %)}
            {:child-schema (constantly :c)} {}]))))

(deftest any-key-error-test
  (let [problems [{::schema/undeclared nil} {::schema/undeclared "why"}
                  {:id ["should be an integer"]}]]
    (is (= [{:id ["should be an integer"]} {::schema/undeclared "why"}
            {::schema/undeclared nil} nil]
           (map #((any-key-error (map constantly %)) :k)
             [problems (take 2 problems) (take 1 problems)
              (cons nil problems)])))))

(deftest merge-infos-test
  ;; maps: the keys one alternative declares, under the union of their schemas
  (is (= [#{:a :b} #{:x :y}]
         (let [m (#'schema/merge-infos
                  (map get-schema-info
                    [{:a {:x :any}} {:a {:y :any} :b :number}]))]
           [(:valid-keys m) (:valid-keys ((:child-schema m) :a))])))
  ;; an open alternative accepts every key, under :any
  (is (= [nil :any]
         (let [m (#'schema/merge-infos
                  (map get-schema-info [{:a :number} :map]))]
           [(:valid-keys m) (:type ((:child-schema m) :z))])))
  ;; a key error refuses a key only when every alternative refuses it
  (is (= [nil nil "keyword"]
         (let [m (#'schema/merge-infos
                  [{:type :map :key-error #(when-not (keyword? %) "keyword")}
                   {:type :map :valid-keys #{"s"}}])]
           (map (:key-error m) [:k "s" 1]))))
  ;; tuples merge position by position, a tuple and a seq element by element
  (is (= [[:string :number nil] :string]
         (let [t (#'schema/merge-infos
                  [(tuple :string) (tuple :string :number)])
               s (#'schema/merge-infos
                  [(tuple :string) (get-schema-info (seq-of :string))])]
           [(map (comp :type (:child-schema t)) [0 1 2])
            (:type ((:child-schema s) 5))])))
  ;; leaves of one type keep it
  (is (= [:string :leaf]
         (map #(:type (#'schema/merge-infos (map get-schema-info %)))
           [[:string :string] [:string :number]]))))

(deftest at-length-test
  ;; a tuple of that length, a shorter one, a longer one, and a list
  (is (= [[:string :number nil] nil nil [:string :string nil] [:any :any nil]]
         (map (fn [info]
                (when-let [{:keys [child-schema]} (#'schema/at-length info 2)]
                  (map child-schema (range 3))))
           [(tuple :string :number) (tuple :string) (tuple :string :number :any)
            (info {:type :seq :child-schema (constantly :string)})
            {:type :seq}]))))

#?(:cljs nil
   :default
     (deftest all-of-test
       ;; alternatives of one kind merge
       (is (like? {:type :map :valid-keys #{:a :b}}
                  (union-of [{:a :number} {:b :number}])))
       ;; several kinds stay apart, nested unions flatten
       (is (like? {:type :union :parts {:leaf {:type :leaf} :map {:type :map}}}
                  (union-of [(union-of [:string :number]) {:a :number}])))
       ;; an :any alternative accepts everything, and no schemas give nil
       (is (= [:any nil] (map (comp :type union-of) [[:any {:a :number}] []])))
       ;; a tuple counts for a value of its length only, position by position
       (is (= [[:any] [:leaf :any] [:number :number :number]]
              (let [{:keys [resolve]} (union-of [(tuple :string :any)
                                                 (tuple :any)
                                                 (seq-of :number)])]
                (map (fn [v]
                       (map (comp :type
                                  get-schema-info
                                  (:child-schema (resolve v)))
                         (range (count v))))
                  [[1] [1 2] [1 2 3]]))))
       ;; also next to a union that picks by value
       (is (= :string
              (let [{:keys [resolve]}
                      (union-of [(tagged-info :s [{:a :any}] (constantly nil))
                                 (tuple :string) (tuple :number :any)])]
                (:type (get-schema-info
                         ((:child-schema (narrow (resolve ["a"]) :seq)) 0))))))
       ;; a map and a lookup have no length
       (is (= [:union :union]
              (let [{:keys [resolve]} (union-of [(tuple :string)
                                                 (tuple :string :any)
                                                 {:a :number}])]
                (map (comp :type resolve)
                  [{:a 1}
                   (reify
                     clojure.lang.ILookup
                       (valAt [_ _] 1)
                       (valAt [_ _ _] 1))]))))
       ;; every tuple counts for a value that fits none
       (is (= [true true false]
              (map #(some? ((:child-schema ((:resolve (union-of [(tuple :string)
                                                                 (tuple :string
                                                                        :any)]))
                                             [1 2 3]))
                             %))
                [0 1 2])))))

(deftest tagged-info-test
  ;; a pattern may name a key of any alternative, a value has those of its own
  (is
    (= [#{:a :b} [#{:a} #{} #{:b}]]
       (let [{:keys [valid-keys resolve]}
               (tagged-info :s [{:a :any} {:b :any}] #(when (:a %) {:a :any}))]
         [valid-keys
          (map (comp :valid-keys resolve)
            [{:a 1} {} (with-meta {} {::schema/branches {:s {:b :any}}})])]))))

(deftest narrow-test
  ;; a union narrows to the part a map or seq meets, nil when there is none
  (is (= [:map nil]
         (let [u (union-of [:string {:a :number}])]
           [(:type (narrow u :map)) (narrow u :seq)]))))

(deftest with-other-keys-test
  (let [keys-of (fn keys-of [info]
                  (map #(if (key-problem info %)
                          :refused
                          (:type (get-schema-info ((:child-schema info) %))))
                    [:a :b "s"]))
        own (get-schema-info {:a :number})]
    ;; the others declare their keys, check them, take any key, or are no map
    (is (= [[:number :string :refused] [:number :refused :string]
            [:number :any :any] [:number :string :refused]
            [:number :refused :refused]]
           (map #(keys-of (with-other-keys own (get-schema-info %)))
             [{:a :string :b :string}
              (info {:type :map
                     :key-error #(when-not (string? %) "no")
                     :child-schema (constantly :string)}) :any
              (union-of [:string {:b :string}]) :string])))
    ;; the value picks the others by the keys that are not its own
    (is (= [:number :string :refused]
           (let [{:keys [resolve]} (with-other-keys own
                                                    (tagged-info
                                                      :s
                                                      [{:b :string}]
                                                      #(when-not (:a %)
                                                         {:b :string})))]
             (keys-of (resolve {:a 1 :b "x"})))))
    ;; a key of a union depends on the value when it does in one of its parts
    (is (= [[false true] [false true] [true true]]
           (let [tagged (tagged-info :s [{:b :string}] (constantly nil))
                 mixed (with-other-keys own tagged)]
             (map (fn [schemas] (map #(by-value? (union-of schemas) %) [:a :b]))
               [[mixed] [mixed {:a :string}] [mixed tagged]]))))))

#?(:clj (deftest clojure-data-test
          ;; an array of the host, a sequence that is no collection, and a string
          (is (= [[:seq [1]] [:seq [1]] [nil "s"]]
                 (map (juxt #'schema/value-kind #'schema/clojure-data)
                   [(object-array [1]) (eduction [1]) "s"])))
          ;; a primitive array, an object that holds a value, and one that holds none
          (is (= [nil :holder nil]
                 (map #'schema/value-kind
                   [(byte-array 1) (atom 1) (Object.)])))))

#?(:clj
     (deftest filter-by-schema-test
       ;; a seq or set element by element
       (is (= [[{:a 1}] #{{:a 1}} [{:a 1}]]
              (map #(filter-by-schema % (seq-of {:a :number}))
                [[{:a 1 :z 0}] #{{:a 1 :z 0}} (list {:a 1 :z 0})])))
       ;; a vector stays a vector, another seq becomes a lazy seq
       (is (= [true false]
              (map (comp vector? #(filter-by-schema % (seq-of :number)))
                [[1] '(1)])))
       ;; a position past the end of a tuple is dropped
       (is (= [1 2 nil] (filter-by-schema [1 2 3] (tuple :number :number))))
       ;; :any, and a map or seq schema that declares nothing, keep the value whole
       (is (= [{:z 0} {:z 0} [{:z 0}]]
              (map filter-by-schema [{:z 0} {:z 0} [{:z 0}]] [:any :map :seq])))
       ;; a collection the schema declares no map or seq for is dropped, other values pass
       (is (= [nil nil 5]
              (map filter-by-schema
                [[1] {:a 1} 5]
                [{:a :number} :string {:a :number}])))
       ;; a key is trimmed to what the schema of the keys declares
       (is (= [{{:id 1} 2} {{:id 1} 2} {{:id 1} 2} {{:id 1} 2}]
              (let [by-id (info {:type :map
                                 :key-error (constantly nil)
                                 :key-schema (constantly {:id :number})
                                 :child-schema (constantly :any)})]
                (map #(filter-by-schema {{:id 1 :pw "s"} 2} %)
                  [by-id (union-of [by-id {:a :number}])
                   (all-of [by-id :map
                            (info {:type :map
                                   :key-error (constantly nil)
                                   :child-schema (constantly :any)})])
                   (with-other-keys (get-schema-info {:a :number}) by-id)]))))
       ;; an own key next to other keys is declared whole
       (is (= {{:id 1 :own 1} 2 {:id 2} 3}
              (let [by-id (info {:type :map
                                 :key-schema (constantly {:id :number})})]
                (filter-by-schema {{:id 1 :own 1} 2 {:id 2 :pw "s"} 3}
                                  (with-other-keys (get-schema-info
                                                     {{:id 1 :own 1} :number})
                                                   by-id)))))
       ;; an entry goes with its key when the schema of the keys declares no map
       (is (= [{2 :b} {nil :c}]
              (map #(filter-by-schema %
                                      (info {:type :map
                                             :key-schema (constantly :number)
                                             :child-schema (constantly :any)}))
                [{{:id 1} :a 2 :b} {nil :c}])))
       ;; a union trims by the alternatives of the value's kind
       (is (= {:a 1}
              (filter-by-schema {:a 1 :z 0} (union-of [:string {:a :number}]))))
       (is (= [{:a 1} [true true false] {:a 1}]
              (let [m {:a 1 :z 0}
                    lookup (reify
                             clojure.lang.ILookup
                               (valAt [_ k] (get m k))
                               (valAt [_ k nf] (get m k nf)))]
                [(filter-by-schema lookup {:a :number :b :number} #{})
                 (map #(identical? lookup (filter-by-schema lookup % #{}))
                   [:map :any :string])
                 (filter-by-schema lookup :map #{} {:named {:a nil :b nil}})])))
       ;; with :read?, a source of items is a vector, at any depth
       (is (like? [{:s [{:a 1}]} {:s #(not (coll? %))}]
                  (let [source (reify
                                 clojure.lang.Seqable
                                   (seq [_] (seq [{:a 1 :z 0}])))]
                    (map #(filter-by-schema {:s source}
                                            {:s (seq-of {:a :number})}
                                            #{}
                                            %)
                      [{:read? true} nil]))))
       ;; also in a key, but not an opaque one, and a lookup is no seq
       (is
         (= [{{:ids [1]} 2} true nil]
            (let [source (reify
                           clojure.lang.Seqable
                             (seq [_] (seq [1])))
                  lookup (reify
                           clojure.lang.ILookup
                             (valAt [_ _] 1)
                             (valAt [_ _ _] 1))
                  ids (info {:type :map
                             :key-schema (constantly {:ids (seq-of :number)})
                             :child-schema (constantly :any)})]
              [(filter-by-schema {{:ids source} 2} ids #{} {:read? true})
               (identical? source
                           (filter-by-schema source
                                             (seq-of :number)
                                             #{source}
                                             {:read? true}))
               (filter-by-schema lookup (seq-of :number) #{} {:read? true})])))
       ;; with :named, a source is read by these keys only, and one without options is not read
       (is (= [{1 {:n 1}} false]
              (let [source #(reify
                              clojure.lang.ILookup
                                (valAt [_ k] (get % k))
                                (valAt [_ k nf] (get % k nf))
                              clojure.lang.Seqable
                                (seq [_] (throw (ex-info "listed" {}))))
                    row (info {:type :map
                               :child-schema (constantly {:n :number})})
                    r (filter-by-schema {:s (source {1 {:n 1 :z 0} 2 {:n 2}})
                                         :t (source {})}
                                        {:s row :t row}
                                        #{}
                                        {:named {:s {:named {1 nil}}}})]
                [(:s r) (map? (:t r))])))
       ;; a collection of the host is trimmed, and is the same object when the schema declares nothing
       (is (= [[{:a 1}] [true true false]]
              (let [a (object-array [{:a 1 :z 0}])]
                [(filter-by-schema a (seq-of {:a :number}))
                 (map #(identical? a (filter-by-schema a %))
                   [:any :seq :string])])))
       ;; an object that holds values is dropped, unless :any is declared, and another object passes
       (is (= [[false false false true] [true true true true]]
              (for [v [(atom {:z 0}) (Object.)]]
                (map #(some? (filter-by-schema v %))
                  [{:a :number} (union-of [:string {:a :number}]) :string
                   :any]))))))

#?(:cljs nil
   :default
     (deftest read-declared-test
       ;; no reason to refuse a lookup when the schema lists its keys
       (is (= [{:l [{:a 1}]} "The schema does not list the keys of this lookup"]
              (let [lookup (reify
                             clojure.lang.ILookup
                               (valAt [_ _] 1)
                               (valAt [_ _ _] 1))]
                (map #(unreduced (#'schema/read-declared
                                  {:l (list lookup)}
                                  {:l (seq-of %)}
                                  #{}
                                  {:read? true}))
                  [{:a :number}
                   (info {:type :map :child-schema (constantly :number)})]))))
       ;; another exception is no reason
       (is (like? {:error/message "other"}
                  (thrown (fn []
                            (#'schema/read-declared
                             {:a 1}
                             (info {:type :map
                                    :child-schema
                                      (fn [_] (throw (ex-info "other" {})))})
                             #{}
                             nil)))))))

(deftest same-declared?-test
  ;; equal in what both schemas declare, not equal there, and no schema
  (is (= [true false false]
         (let [x (with-meta 'x {::schema/schema {:n :number}})
               y (with-meta 'x {::schema/schema {:n :number :age :number}})]
           [(same-declared? [x {:n 1 :pw 1}] [y {:n 1 :age 9 :pw 2}])
            (same-declared? [x {:n 1}] [y {:n 2}])
            (same-declared? '[x {:n 1}] '[x {:n 1 :pw 2}])]))))

(deftest wrap-with-schema-filter-test
  ;; trims :val and each var, and records the var schemas
  (is (= '[{:val {:a 1} :vars {x {:a 1}}} {x {:a :number}}]
         (let [x (with-meta 'x {::schema/schema {:a :number}})
               r ((wrap-with-schema-filter (constantly {:val {:a 1 :z 0}
                                                        :vars {x {:a 1 :z 0}}})
                                           {:a :number}
                                           :reason)
                   nil)]
           [r (::schema/var-schemas (meta r))])))
  ;; a failure loses its :value
  (is (= {:reason "r" :value nil}
         ((wrap-with-schema-filter (constantly {:reason "r" :value {:z 0}})
                                   :any
                                   :reason)
           nil)))
  ;; an :opaque failure keeps the value :opaque flagged
  (is (= {:reason "r" :matcher-type :opaque :value :e}
         ((wrap-with-schema-filter
            (constantly {:reason "r" :matcher-type :opaque :value :e})
            :any
            :reason)
           nil))))

(deftest accepts?-test
  ;; what each kind of schema accepts
  (is (= [true true true true true true true true]
         (map (fn [[t info]] (boolean (#'schema/accepts? info t)))
           [[:one {:type :string}] [:seq {:type :any}] [:map {:type :map}]
            [:seq {:type :seq}] [:map {:type :union :parts {:map {:type :map}}}]
            [:regex {:type :string}] [:pred {:type :map}]
            [:val {:type :map}]])))
  ;; and what it refuses
  (is (= [false false false false false]
         (map (fn [[t info]] (boolean (#'schema/accepts? info t)))
           [[:seq {:type :map}] [:map {:type :seq}]
            [:seq {:type :union :parts {:map {:type :map}}}]
            [:map {:type :string}] [:regex {:type :map}]]))))

(deftest mark-var-test
  (is (= '[{x :string} {xs [:string]} {} {}]
         (map #(form (#'schema/var-schemas (#'schema/mark-var % :string)))
           '[(? :var x (? :any)) (? :repeat (? :any) :min 0 :as xs)
             (? :repeat (? :any) :min 0) (? :map)]))))

(deftest first-var-length-test
  (is (= [1 nil]
         [(#'schema/first-var-length
           '(? :seq (? :one a) (? :repeat b) (? :term))
           seq?)
          (#'schema/first-var-length '(? :seq (? :one a) (? :term)) seq?)])))

(deftest whole-value-type-test
  (is (= [:any :val :map :seq :seq]
         (map #'schema/whole-value-type
           ['(? :any) '(? :val 1) '(? :val {:a 1}) '(? :val #{1})
            (list '? :val (object-array 1))]))))

(deftest trim-other-kind-test
  ;; a map for a :seq pattern, under a union with a map and under a list, and a map for a :map pattern
  (is (= [{:a 1} nil {:a 1 :z 0}]
         (map (fn [[ptn-type schema]]
                (#'schema/trim-other-kind {:a 1 :z 0} ptn-type schema #{}))
           [[:seq (union-of [{:a :number} (seq-of :any)])] [:seq (seq-of :any)]
            [:map {:a :number}]]))))

(deftest passes-trimmed?-test
  (is (= [true true true false false]
         (map #(#'schema/passes-trimmed? % seq?)
           '[(? :sub f) (? :pred f) (? :var x (? :-> (? :regex r) (? :any)))
             (? :or (? :pred f) (? :any)) (? :map :a (? :sub f))]))))

(deftest reads-test
  ;; nothing, the keys of a map, and all
  (is (= [nil {:named {1 nil 2 {:read? true}}} {:read? true}]
         (map #(#'schema/reads % seq?)
           '[(? :any) (? :map 1 (? :any) 2 (? :var x (? :any))) (? :seq)])))
  ;; what each alternative and each step reads
  (is
    (= [{:named {1 {:named {3 nil}} 2 nil}} {:read? true}]
       (map #(#'schema/reads % seq?)
         '[(?
            :or
            (? :map 1 (? :map 3 (? :any)) 2 (? :any))
            (? :map 1 (? :any))
            (? :any)) (? :-> (? :map 1 (? :any)) (? :pred f))]))))

(deftest hides?-test
  (is (= [false false false false]
         (map hides? [:any :map (seq-of :map) (union-of [:string :map])])))
  (is (= [true true true true]
         (map hides?
           [{:a :any} (seq-of {:a :any}) (union-of [:map (seq-of {:a :any})])
            :number]))))

(deftest undeclared-path-test
  (is (= [nil [:a] [:a 1 :b] nil]
         (map #(#'schema/undeclared-path {:a [1 {:b 2}]} %)
           [{:a [1 {:b 2}]} {} {:a [1 {}]} {:a nil}]))))

(deftest guess-problem-test
  ;; an undeclared field, under a value that hides something and under an open one, and a declared field
  (is (= [{::schema/undeclared {:pw ["disallowed key"]}} nil nil]
         (let [by-id #(hash-map :key-schema (constantly {:id :number})
                                :child-schema (constantly %))]
           [(#'schema/guess-problem (by-id {:name :string}) {:id 1 :pw "s"})
            (#'schema/guess-problem (by-id :map) {:id 1 :pw "s"})
            (#'schema/guess-problem (by-id {:name :string}) {:id 1})])))
  ;; in a set, a field has no path
  (is (= {::schema/undeclared nil}
         (#'schema/guess-problem
          {:key-schema (constantly (seq-of {:id :number}))
           :child-schema (constantly {:name :string})}
          #{{:id 1 :pw "s"}}))))

#?(:cljs nil
   :default
     (deftest check-pattern!-test
       ;; each variable marked with the schema of its value
       (is (like? ['(? :map :a (? :var x (? :any))) '{x {:type :number}}]
                  (let [ptn (check-pattern! '(? :map :a (? :var x (? :any)))
                                            {:a :number}
                                            seq?)]
                    [(last ptn) (#'schema/var-schemas (flatten ptn))])))
       ;; a test meets the declared keys only, and trims for itself in a chain, but
       ;; not what a function or a :regex gave
       (is
         (= '[({:a 1} {:a 1} {:a 1}) ({:a 1} {:a 1}) ((? :pred f) (? :pred f))]
            (let [schema (union-of [:string {:a :number}])
                  trimmed (fn [ptn]
                            ((-> ptn
                                 (nth 2)
                                 (nth 2))
                              {:a 1 :z 0}))
                  after (fn [step]
                          (last (check-pattern! (list '? :-> step '(? :pred f))
                                                schema
                                                seq?)))]
              [(map #(trimmed (check-pattern! % schema seq?))
                 ['(? :val {:a 1 :z 0}) '(? :pred f) (list '? :sub inc)])
               (map (comp trimmed after)
                 ['(? :any) (list '? :or (list '? :sub inc) '(? :any))])
               (map after [(list '? :sub '(? :any) inc) '(? :regex r)])])))
       ;; a test reads a source, and a map pattern reads one only under a key that depends on the value
       (is
         (like? [[{:n 1}] {:s #(not (coll? %)) :b [{:n 1}]}]
                (let [source (reify
                               clojure.lang.Seqable
                                 (seq [_] (seq [{:n 1 :z 0}])))
                      rows (seq-of {:n :number})
                      trimmed (fn [ptn schema v]
                                ((-> (check-pattern! ptn schema seq?)
                                     (nth 2)
                                     (nth 2))
                                  v))]
                  [(trimmed '(? :pred f) (union-of [:string rows]) source)
                   (trimmed
                     '(? :map :s (? :seq) :b (? :seq))
                     (with-other-keys
                       (get-schema-info {:s rows})
                       (tagged-info :t [{:b rows}] (constantly {:b rows})))
                     {:s source :b source})])))
       ;; a map or seq to compare fits a schema of its kind only
       (is (= [:-> :val]
              (map #(second (check-pattern! '(? :val {:a 1}) % seq?))
                [{:a :number} :any])))
       (is (like?
             {:error/message #"Schema violation: pattern :val vs schema :seq.*"}
             (thrown
               (fn []
                 (check-pattern! '(? :val {:a 1}) (seq-of :number) seq?)))))
       ;; refuses an undeclared key, and a pattern of a kind the schema does not accept
       (is (like? {:error/message "Key :b not in schema"}
                  (thrown (fn []
                            (check-pattern! '(? :map :b (? :any))
                                            {:a :number}
                                            seq?)))))
       (is (like? {:error/message
                     "Key not in schema: {:pw [\"disallowed key\"]}"}
                  (thrown (fn []
                            (check-pattern!
                              '(? :map {:id 1 :pw "s"} (? :any))
                              (info {:type :map
                                     :key-schema (constantly {:id :number})
                                     :child-schema (constantly {:a :number})})
                              seq?)))))
       (is (like?
             {:error/message "Schema violation: pattern :map vs schema :string"}
             (thrown (fn []
                       (check-pattern! '(? :map :a (? :any)) :string seq?)))))
       ;; refuses a :sub of a keyword, which reads a key no part of the union declares
       (is (like? {:error/message
                     "(? :sub :secret) needs a function under a schema"}
                  (thrown (fn []
                            (check-pattern! '(? :sub :secret)
                                            (union-of [:string {:name :string}])
                                            seq?)))))
       ;; with a hint for a seq schema
       (is
         (like?
           {:error/message
              "Schema violation: pattern :map vs schema :seq (the schema declares a list, no lookup by key)"}
           (thrown
             (fn []
               (check-pattern! '(? :map :a (? :any)) (seq-of :number) seq?)))))
       ;; each element against the schema at its position, none past the end
       (is (like? '{x :number}
                  (#'schema/var-schemas
                   (flatten (check-pattern!
                              '(? :seq (? :one (? :var x (? :any))) (? :term))
                              (tuple :number)
                              seq?)))))
       (is (like? {:error/message "Position 1 not in schema"}
                  (thrown
                    (fn []
                      (check-pattern!
                        '(? :seq (? :one (? :any)) (? :one (? :any)) (? :term))
                        (tuple :number)
                        seq?)))))
       ;; after a variable-length element, the value is trimmed before it matches,
       ;; and each element meets the union of the positions it may hold
       (is
         (= [:-> [{:a 1} {:b 1}] '{x #{:a} mid #{:b :c} y #{:b :c}}]
            (let [ptn (check-pattern!
                        '(?
                          :seq
                          (? :one (? :var x (? :any)))
                          (? :repeat (? :any) :min 0 :as mid)
                          (? :one (? :var y (? :any)))
                          (? :term))
                        (tuple {:a :number} {:b :number} {:c :number})
                        seq?)
                  trim (-> ptn
                           (nth 2)
                           (nth 2))]
              [(second ptn) (trim [{:a 1 :z 0} {:b 1 :z 0}])
               (into {}
                     (map (fn [[k s]] [k (:valid-keys (get-schema-info s))]))
                     (update (#'schema/var-schemas (flatten ptn))
                             'mid
                             #((:child-schema (get-schema-info %)) 0)))])))))
