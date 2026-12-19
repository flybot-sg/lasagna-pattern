(ns sg.flybot.pullable.collection.malli-rct-test
  "RCT blocks that need Malli. Outside src so rct-clr skips them."
  (:require [sg.flybot.pullable.collection :as coll]
            [sg.flybot.pullable.collection.malli :refer [lookup-key-schema validated write-key-schema]]
            [malli.core :as m]
            [sg.flybot.pullable.sample :refer [generate]]))

^:rct/test
(comment
  (def v-coll (coll/collection (coll/atom-source) {:indexes #{#{:id}}}))
  (def writes {:query  [:map {:closed true} [:id :int]]
               :create [:map {:closed true} [:name :string]]
               :update [:map {:closed true} [:name {:optional true} :string]]
               :delete true})
  (def v (validated v-coll writes))

  ;; an allowed write reaches the collection, a refused one never does
  [(:name (coll/mutate! v nil {:name "Alice"}))
   (:error (coll/mutate! v nil {:name "Bob" :admin? true}))
   (count v)]
  ;=>
  ["Alice"
   {:type :invalid-mutation :message "[nil {:admin? [\"disallowed key\"]}]"}
   1]

  ;; an update checks the query and the value together
  (:message (:error (coll/mutate! v {:id "1"} {:name 42})))
  ;=> "[{:id [\"should be an integer\"]} {:name [\"should be a string\"]}]"

  ;; a delete checks only the query
  [(:type (:error (coll/mutate! v {:bogus 1} nil))) (coll/mutate! v {:id 1} nil)]
  ;=> [:invalid-mutation true]

  ;; a write `schemas` has no schema for is refused
  (:message (:error (coll/mutate! (validated v-coll (dissoc writes :update)) {:id 1} {:name "x"})))
  ;=> "update is not allowed"

  ;; write-key-schema: one branch per allowed write, a delete only with :delete
  (map (partial m/validate (write-key-schema (dissoc writes :delete)))
       [[nil {:name "A"}] [{:id 1} nil] [{:id 1} {:name "A"}] [nil nil]])
  ;=> [true false true false]

  (write-key-schema {:update [:map]})
  ;throws=>> {:error/message #"No write allowed"}

  ;; the form holds no function, so it serializes for /_schema
  (write-key-schema {:query :map :create :map :delete true})
  ;=>
  [:orn
   [:create [:tuple {:key-shape [:tuple :nil :map]} :nil :map]]
   [:delete [:tuple {:key-shape [:tuple :map :nil]} :map :nil]]]

  ;; lookup-key-schema takes a read key or an allowed write
  (map (partial m/validate (lookup-key-schema [:map [:id :int]] writes))
       [{:id 1} [nil {:name "A"}] {:id "1"} [nil nil]])
  ;=> [true true false false]
  )

^:rct/test
(comment
  ;; Basic generation
  (int? (generate :int {:seed 42})) ;=> true

  ;; Map schema
  (map? (generate [:map [:id :int] [:name :string]] {:seed 42})) ;=> true

  ;; Vector with :min guarantees minimum items
  (let [result (generate [:vector :int] {:min 5 :seed 42})]
    (>= (count result) 5)) ;=> true
  )
