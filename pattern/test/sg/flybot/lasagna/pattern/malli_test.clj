(ns sg.flybot.lasagna.pattern.malli-test
  "The tests that need Malli, which has no ClojureCLR port."
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]
            [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.lasagna.pattern.impl :refer [compile-pattern vmr]]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.pattern.schema :as schema]))

(defn- items
  "Schema of a list of `item`, and of an item for each key `k` takes."
  [k item]
  [:or [:vector item] [:map-of k item]])

(def UserId :int)

(deftest items-test
  ;; [:map-of K X] allows lookup patterns like {{:id 1} ?u}
  (let [user [:map [:id :int] [:name :string]]]
    ;; a :vector alone takes no lookup key
    (is
      (=
        [:pattern
         "Schema violation: pattern :map vs schema :seq (the schema declares a list, no lookup by key)"]
        ((juxt :matcher-type :reason)
          ((compile-pattern '{:users {{:id 1} ?u}}
                            {:schema (pm/schema [:map
                                                 [:users [:vector user]]])})
            (vmr {:users {{:id 1} {:id 1 :name "Alice"}}})))))
    ;; With a :map-of - a lookup pattern compiles
    (is (like? fn?
               (compile-pattern
                 '{:users {{:id 1} ?u}}
                 {:schema (pm/schema [:map [:users (items :map user)]])})))
    ;; Invalid field in the value pattern of a lookup returns failing matcher
    (is (= :schema
           (let [m (compile-pattern
                     '{:users {{:id 1} {:invalid ?x}}}
                     {:schema (pm/schema [:map [:users (items :map user)]])})]
             m ;=>> fn?
             (:matcher-type (m (vmr {}))))))
    ;; Valid field in the value pattern of a lookup
    (is (like? fn?
               (compile-pattern
                 '{:users {{:id 1} {:name ?n}}}
                 {:schema (pm/schema [:map [:users (items :map user)]])})))
    ;; Deeply nested: a lookup inside a lookup
    (is (like? fn?
               (compile-pattern
                 '{:depts {{:id "eng"} {:members {{:id 1} ?member}}}}
                 {:schema (pm/schema [:map
                                      [:depts
                                       (items :map
                                              [:map [:id :string]
                                               [:members
                                                (items :map user)]])]])})))))

(deftest items-test-2
  (let [keyed (pm/schema [:map
                          [:users
                           (items [:map {:closed true} [:id :int]]
                                  [:map [:id :int] [:name :string]])]])]
    (is (= {'u {:id 1 :name "Alice"}}
           (:vars ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
                    (vmr {:users {{:id 1} {:id 1 :name "Alice"}}})))))
    (is (= "Invalid key: {:id [\"should be an integer\"]}"
           (:reason ((compile-pattern '{:users {{:id "1"} ?u}} {:schema keyed})
                      (vmr {})))))
    (is (= "Key not in schema: {:x [\"disallowed key\"]}"
           (:reason ((compile-pattern '{:users {{:id 1 :x 2} ?u}}
                                      {:schema keyed})
                      (vmr {})))))
    (is (= "Invalid key: {:id [\"should be an integer\"]}"
           (:reason ((compile-pattern '{:users {{:id "1"}
                                                  {:name (?n :when string?)}}}
                                      {:schema keyed})
                      (vmr {})))))
    (is (= {'all [1 2]}
           (:vars ((compile-pattern '{:users ?all} {:schema keyed})
                    (vmr {:users [1 2]})))))
    (is (= {'u {:id 1}}
           (:vars ((compile-pattern
                     '{:users {{:id "1"} ?u}}
                     {:schema (pm/schema [:map
                                          [:users
                                           (items :map [:map [:id :int]])]])})
                    (vmr {:users {{:id "1"} {:id 1}}})))))
    ;; a key schema that is no schema fails with the schema, before any pattern
    (is (like? {:error/message ":malli.core/invalid-schema"}
               (thrown (fn [] (pm/schema [:map [:xs (items 42 :any)]])))))
    (let [by-id (pm/schema [:map
                            [:history
                             [:map-of [:map {:closed true} [:id :int]]
                              [:map [:title :string]]]]])]
      (is (= {'v {:title "t"}}
             (:vars ((compile-pattern '{:history {{:id 1} ?v}} {:schema by-id})
                      (vmr {:history {{:id 1} {:title "t"}}})))))
      (is (= "Invalid key: {:id [\"should be an integer\"]}"
             (:reason ((compile-pattern '{:history {{:id "1"} ?v}}
                                        {:schema by-id})
                        (vmr {})))))
      (is (= "Key :bogus not in schema"
             (:reason ((compile-pattern '{:history {{:id 1} {:bogus ?x}}}
                                        {:schema by-id})
                        (vmr {})))))
      ;; a key takes only the fields that its schema lists, :closed or not
      (is (= "Key not in schema: {:pw [\"disallowed key\"]}"
             (:reason ((compile-pattern '{{:id 1 :pw "s"} ?v}
                                        {:schema (pm/schema
                                                   [:map-of [:map [:id :int]]
                                                    [:map [:title :string]]])})
                        (vmr {})))))
      ;; a key schema by form: a wrong value is :pattern, an undeclared map key or
      ;; a form with no branch is :schema
      (let [by-form (pm/schema [:map
                                [:xs
                                 (items [:multi {:dispatch map?}
                                         [true
                                          [:map {:closed true} [:id :int]]]]
                                        :any)]])]
        (is (= [[:pattern "Invalid key: {:id [\"should be an integer\"]}"]
                [:schema "Key not in schema: {:v [\"disallowed key\"]}"]
                [:schema "Key not in schema"]]
               (map #((juxt :matcher-type :reason)
                        ((compile-pattern {:xs {% '?x}} {:schema by-form})
                          (vmr {})))
                 [{:id "1"} {:id 1 :v 2} [1]])))
        ;; an :or of keys: a wrong value is :pattern, a nil that no alternative takes
        ;; there, or a value in place of a nil, is :schema
        (let [by-id-or-new (pm/schema [:map
                                       [:xs
                                        [:map-of
                                         [:or [:map {:closed true} [:id :int]]
                                          [:tuple :nil
                                           [:and
                                            [:map {:closed true} [:n :string]]
                                            [:fn {:error/message "no blank"}
                                             #(not= "" (:n %))]]]] :any]]])]
          (is (= [[:pattern "Invalid key: {:id [\"should be an integer\"]}"]
                  [:pattern "Invalid key: [nil {:n [\"should be a string\"]}]"]
                  [:pattern "Invalid key: [nil [\"no blank\"]]"]
                  [:schema "Key not in schema: [nil {:v [\"disallowed key\"]}]"]
                  [:schema "Key not in schema"] [:schema "Key not in schema"]]
                 (map #((juxt :matcher-type :reason)
                          ((compile-pattern {:xs {% '?x}}
                                            {:schema by-id-or-new})
                            (vmr {:xs {}})))
                   [{:id "1"} [nil {:n 1}] [nil {:n ""}] [nil {:n "a" :v 2}]
                    [{:id 1} {:n "a"}] [{:id 1} nil]])))
          ;; a wrong value in a :tuple key
          (is (= "Invalid key: [[\"should be an integer\"]]"
                 (:reason ((compile-pattern
                             '{:xs {["a" 1] ?x}}
                             {:schema (pm/schema [:map
                                                  [:xs
                                                   [:map-of [:tuple :int :int]
                                                    :any]]])})
                            (vmr {})))))
          ;; a key that a function of the schema throws for is refused
          (is (= [nil "Key -1 not in schema" "Key not in schema"]
                 (map #(:reason ((compile-pattern
                                   {% '?x}
                                   {:schema (pm/schema [:map-of 'pos? :any])})
                                  (vmr {})))
                   [1 -1 "a"])))
          ;; a :map key schema takes a map
          (is (= [nil :schema]
                 (map #(:matcher-type
                         ((compile-pattern
                            {:users {% '?u}}
                            {:schema (pm/schema [:map
                                                 [:users (items :map :any)]])})
                           (vmr {:users {}})))
                   [{:id 1} [nil {:id 1}]])))
          ;; Results are trimmed: each value of a :map-of and an element from a lookup,
          ;; each element of a :set
          (is (= [{:users {{:id 1} {:id 1 :name "A"}}} {'u {:id 1 :name "A"}}]
                 ((juxt :val :vars)
                   ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
                     (vmr {:users {{:id 1} {:id 1 :name "A" :age 30}}})))))
          (is (= {'h {{:id 1} {:title "t"}}}
                 (:vars ((compile-pattern '{:history ?h} {:schema by-id})
                          (vmr {:history {{:id 1} {:title "t" :draft "d"}}})))))
          (is (= {'t #{{:name "a"}}}
                 (:vars ((compile-pattern
                           '{:tags ?t}
                           {:schema (pm/schema
                                      [:map
                                       [:tags [:set [:map [:name :string]]]]])})
                          (vmr {:tags #{{:name "a" :id 1}}})))))
          ;; A Malli :tuple trims each element to the schema at its position
          (is (= '{x {:a 1} rest ({:b 2})}
                 (:vars ((compile-pattern '[?x ?rest*]
                                          {:schema (pm/schema
                                                     [:tuple [:map [:a :int]]
                                                      [:map [:b :int]]])})
                          (vmr [{:a 1 :z 0} {:b 2 :z 0}])))))
          ;; References resolve before trimming: :ref, a registry key, :merge
          (let [registry (merge (m/default-schemas)
                                (mu/schemas)
                                {::a [:map [:a :int]]})]
            (is (= [{:a 1} {:a 1} {:a 1 :b 2}]
                   (mapv #(:val ((compile-pattern
                                   '{}
                                   {:schema (pm/schema
                                              (m/schema %
                                                        {:registry registry}))})
                                  (vmr {:a 1 :b 2 :z 0})))
                     [[:ref ::a] ::a [:merge ::a [:map [:b :int]]]])))
            ;; a name has the meaning of the registry around it
            (is (= {:out {:k {:a 1}} :in {:k {:b 2}}}
                   (:val ((compile-pattern
                            '?x
                            {:schema (pm/schema
                                       [:schema
                                        {:registry {::n [:map [:a :int]]
                                                    ::m [:map [:k [:ref ::n]]]}}
                                        [:map [:out [:ref ::m]]
                                         [:in
                                          [:schema
                                           {:registry {::n [:map [:b :int]]}}
                                           [:ref ::m]]]]])})
                           (vmr {:out {:k {:a 1 :b 2}}
                                 :in {:k {:a 1 :b 2}}})))))
            ;; a recursive schema has the same choices at each level
            (is (= [4 4 4 4]
                   (let [m (fn [k] [:map [:k [:maybe [:ref ::n]]] [k :int]])]
                     (->> (schema/get-schema-info
                            (pm/schema [:schema
                                        {:registry {::n [:and
                                                         [:or (m :a) (m :b)]
                                                         [:or (m :c) (m :d)]]}}
                                        [:ref ::n]]))
                          (iterate #((:child-schema %) :k))
                          (map (comp count :choices))
                          (take 4)))))
            ;; :or and :orn keep the keys one alternative declares
            (is (= [{:a 1 :b 2} {:a 1 :b 2}]
                   (mapv #(:val ((compile-pattern '{} {:schema (pm/schema %)})
                                  (vmr {:a 1 :b 2 :z 0})))
                     [[:or [:map [:a :int]] [:map [:b :int]]]
                      [:orn [:x [:map [:a :int]]] [:y [:map [:b :int]]]]])))
            ;; :multi keeps the keys the branch of the value declares, under a key, in
            ;; `$` and in a variable: the default branch when none has its tag, and no
            ;; key when there is no default or :dispatch throws
            (let [item [:multi {:dispatch :type} [:pub [:map [:n :int]]]
                        [:priv [:map [:n :int] [:pw :string]]]]
                  read-item (fn read-item [schema type]
                              (mapv #(:vars ((compile-pattern
                                               %
                                               {:schema (pm/schema schema)})
                                              (vmr {:type type :n 1 :pw "s"})))
                                '[{:n ?n :pw ?pw} ?item]))]
              (is (= '[[{n 1 pw nil} {item {:n 1}}]
                       [{n 1 pw "s"} {item {:n 1 :pw "s"}}]
                       [{n nil pw nil} {item {}}]]
                     (mapv #(read-item item %) [:pub :priv :other])))
              (is (= '[[{n 1 pw nil} {item {:n 1}}] [{n nil pw nil} {item {}}]]
                     (mapv #(read-item % :other)
                       [(conj item [::m/default [:map [:n :int]]])
                        (assoc-in item [1 :dispatch] (comp inc :type))])))
              ;; a union that holds a :multi trims by its branch too
              (is (= '[{n 1 pw nil} {item {:n 1}}]
                     (read-item [:or :string item] :pub)))
              ;; so does an ILookup next to a :map-of, which cannot list its keys
              (is (= '{n 1 pw nil}
                     (let [post {:type :pub :n 1 :pw "s"}
                           lookup (reify
                                    clojure.lang.ILookup
                                      (valAt [_ k] (get post k))
                                      (valAt [_ k nf] (get post k nf)))]
                       (:vars ((compile-pattern
                                 '{:n ?n :pw ?pw}
                                 {:schema (pm/schema [:or item
                                                      [:map-of :string item]])})
                                (vmr lookup))))))
              ;; :and keeps what its schemas declare: an open one adds nothing, beside a
              ;; map, a list, a position or a union, and neither does one that no value or
              ;; not this value can meet
              (let [by-key [:map {:closed true} [:id :int]]
                    with-id [:map [:id :int]]]
                (is (= [{:id 1} {:id 1 :b 2} [{:id 1}] [{:id 1}] {:id 1} {:id 1}
                        {:id 1}]
                       (mapv (fn [[schema v]]
                               (:val ((compile-pattern '?x
                                                       {:schema (pm/schema
                                                                  schema)})
                                       (vmr v))))
                         (let [v {:id 1 :b 2 :pw "s"}]
                           [[[:and with-id [:fn map?] :map] v]
                            [[:and with-id [:map [:b :int]]] v]
                            [[:and (items by-key with-id) 'vector?] [v]]
                            [[:and [:tuple with-id] [:vector :map]] [v]]
                            [[:and [:or :string :map] with-id] v]
                            [[:or with-id [:and [:and :string :map] :map]] v]
                            [[:or with-id [:and item [:map-of :keyword :any]]]
                             v]]))))
                ;; each key schema of an :and must accept a key
                (is (= [nil "Key not in schema"]
                       (map #(:reason ((compile-pattern
                                         {% '?x}
                                         {:schema (pm/schema
                                                    [:and [:map-of :any with-id]
                                                     [:map-of by-key
                                                      with-id]])})
                                        (vmr {})))
                         [{:id 1} [nil {:n 1}]])))
                ;; A sequence schema trims each element to the union of its element schemas
                (is (= [1 {:a 1}]
                       (:val ((compile-pattern
                                '[?n ?m*]
                                {:schema (pm/schema [:cat :int
                                                     [:* [:map [:a :int]]]])})
                               (vmr [1 {:a 1 :z 0}])))))
                ;; a :schema in it is one element, a sequence schema or an entry is not
                (is (= [[[1 2] [3]] [{:a 1} {:b 2} {:b 3}]]
                       (mapv (fn [[schema v]]
                               (:val ((compile-pattern '?x
                                                       {:schema (pm/schema
                                                                  schema)})
                                       (vmr v))))
                         [[[:* [:schema [:* :int]]] [[1 2] [3]]]
                          [[:catn [:x [:map [:a :int]]]
                            [:y [:* [:map [:b :int]]]]]
                           [{:a 1 :z 0} {:b 2 :z 0} {:b 3}]]])))
                ;; the schema under ::m/default is the one of the other keys only
                (let [with-default
                        [:map [:id :int] [:user [:map [:name :string]]]
                         [::m/default [:map-of :string [:map [:n :int]]]]]]
                  (is (= {:id 1 :user {:name "A"} "x" {:n 1}}
                         (:val ((compile-pattern '?x
                                                 {:schema (pm/schema
                                                            with-default)})
                                 (vmr {:id 1
                                       :user {:name "A" :pw "s"}
                                       "x" {:n 1 :pw "s"}
                                       :pw "s"})))))
                  ;; an :andn is an :and
                  (is (= {:id 1 :b 2}
                         (:val ((compile-pattern
                                  '?x
                                  {:schema (pm/schema [:andn [:a with-id]
                                                       [:b :map]
                                                       [:c [:map [:b :int]]]])})
                                 (vmr {:id 1 :b 2 :pw "s"})))))
                  ;; an :enum, a := and empty? keep a collection that they hold, and open no
                  ;; other in a union
                  (is (= [#{:a} [{:a 1}] {:a {:b 1}} [] {} [{:id 1}] {:id 1}]
                         (mapv (fn [[schema v]]
                                 (:val ((compile-pattern '?x
                                                         {:schema (pm/schema
                                                                    schema)})
                                         (vmr v))))
                           [[[:enum #{:a} #{:b}] #{:a}]
                            [[:= [{:a 1}]] [{:a 1 :pw "s"}]]
                            [[:enum :a {:a {:b 1}}] {:a {:b 1 :pw "s"}}]
                            ['empty? []] ['empty? {}]
                            [[:or 'empty? [:enum [1]] [:vector with-id]]
                             [{:id 1 :pw "s"}]]
                            [[:or 'empty? with-id] {:id 1 :pw "s"}]])))
                  ;; an :enum or := has the type of its values, a leaf when they differ
                  (is (= [:keyword :leaf :string :number]
                         (map (comp :type schema/get-schema-info pm/schema)
                           [[:enum :a :b] [:enum :a 1] [:= "x"]
                            [:maybe [:= 1]]])))
                  ;; An empty :map keeps a map whole, unless closed
                  (is (= [{:a 1} {}]
                         (mapv #(:val ((compile-pattern '{}
                                                        {:schema (pm/schema %)})
                                        (vmr {:a 1})))
                           [[:map] [:map {:closed true}]]))))))))))))

(deftest items-test-3
  ;; the :form of a schema is plain data: a function, a regex, a schema in the
  ;; properties of another
  (is (= '[:map {:in :int} [:a [:fn {:error/message "odd"} fn]] [:b [:re "a+"]]
           [:c [:fn fn]]]
         (schema/form (pm/schema [:map {:in (m/schema :int)}
                                  [:a [:fn {:error/message "odd"} odd?]]
                                  [:b [:re #"a+"]] [:c [:fn #'odd?]]]))))
  ;; the name of a var that holds a schema
  (is (= [:map [:id `UserId]] (schema/form (pm/schema [:map [:id #'UserId]]))))
  ;; an :orn for a :multi whose :dispatch is a function only
  (is (= [[:orn {:doc "d"} [true :map]] [:multi {:dispatch :type} [:a :map]]]
         (map (comp schema/form pm/schema)
           [[:multi {:dispatch map? :doc "d"} [true :map]]
            [:multi {:dispatch :type} [:a :map]]]))))
