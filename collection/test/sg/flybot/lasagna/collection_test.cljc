(ns sg.flybot.lasagna.collection-test
  (:require [clojure.test :refer [deftest is]]
            #?(:cljs [sg.flybot.lasagna.collection :as collection :refer
                      [->wire Wireable atom-source collection create! error
                       error? fetch lookup mutate! read-only realize run-key
                       snapshot transact! wrap-mutable write-key? write-op]]
               :default [sg.flybot.lasagna.collection :as collection :refer
                         [->wire Wireable atom-source collection create! delete!
                          error error? fetch lookup mutate! read-only realize
                          run-key snapshot transact! update! wrap-mutable
                          write-key? write-op]])
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftype Box [v]
  Wireable
    (->wire [_] v))

#?(:cljs nil
   :default (definterface Shaped))

#?(:cljs nil
   :default (deftype Square []
              Shaped))

(deftype Later [])

#?(:cljs nil
   :default (deftest realize-test
              ;; converts what ->wire returns, and each Wireable inside it
              (is (= {:a [1 2]} (realize {:a (->Box (->Box [1 (->Box 2)]))})))
              ;; a type extended after a check, and a type extended through its interface
              (is (= [true] (map #(instance? Later %) (realize [(->Later)]))))
              (extend-type Later
                Wireable
                  (->wire [_] :later))
              (extend-type Shaped
                Wireable
                  (->wire [_] :shape))
              (is (= [:later :shape nil]
                     (realize [(->Later) (->Square) nil])))))

(deftest error?-test
  ;; a plain :error key is data
  (is (= [true false false false]
         (map error?
           [(error :forbidden "No") {:error {:type :forbidden}}
            (sorted-map "a" 1) nil]))))

(deftest write-op-test
  ;; a nil query, a nil value, neither, both
  (is (= [:create :delete :update nil]
         (map #(apply write-op %)
           [[nil {:a 1}] [{:id 1} nil] [{:id 1} {:a 1}] [nil nil]]))))

(deftest write-key?-test
  ;; a vector of two maps or nils, not both nil
  (is (= [true false false false false]
         (map write-key?
           [[nil {:a 1}] '(nil {:a 1}) [{:id 1}] [1 2] [nil nil]]))))

(deftest run-key-test
  (let [wk (collection (atom-source))]
    ;; a write key runs mutate! on a Mutable collection
    (is (like? {:id 1 :name "Carol"} (run-key wk [nil {:name "Carol"}])))
    ;; a write key on what is not Mutable returns an error
    (is (like? {:type :forbidden}
               (::collection/error (run-key (read-only wk)
                                            [nil {:name "Eve"}]))))
    ;; a write key on nil
    (is (like? {:type :not-found}
               (::collection/error (run-key nil [nil {:name "Eve"}]))))
    ;; an update or a delete of no item; a create that returns nil did write
    (is (= [:not-found :not-found]
           (map #(:type (::collection/error (run-key wk [{:id 99} %])))
             [{:name "Eve"} nil])))
    (is (nil? (run-key (wrap-mutable wk (constantly nil)) [nil {:name "Eve"}])))
    ;; any other key goes to get
    (is (like? {:name "Carol"} (run-key wk {:id 1})))))

(deftest lookup-by-query-test
  (let [empty-coll (collection (atom-source))]
    ;; a key that is not a map, a write key included: get only reads
    (is (like? {:error/message "A query is a map"}
               (thrown (fn [] (get empty-coll [nil {:name "Dan"}])))))
    ;; Empty query validation
    (is (like? {:error/message "Empty query not allowed"}
               (thrown (fn [] (get empty-coll {})))))))

(deftest Collection-test
  ;; Collection with atom-source
  (let [coll (collection (atom-source) {:indexes #{#{:id} #{:name}}})]
    ;; CREATE via mutate!
    (is (= 1 (:id (mutate! coll nil {:name "Alice"}))))
    (mutate! coll nil {:name "Bob"})
    ;; READ via ILookup
    (is (= "Alice" (:name (get coll {:id 1}))))
    (is (= "Bob" (:name (get coll {:name "Bob"}))))
    ;; LIST via seq
    (is (= 2 (count (seq coll))))
    ;; UPDATE
    (is (= "Alice Updated"
           (:name (mutate! coll {:id 1} {:name "Alice Updated"}))))
    ;; DELETE
    (is (true? (mutate! coll {:id 2} nil)))
    (is (= 1 (count coll)))
    ;; a write refuses the queries a read refuses
    (is (like? {:error/message "No index for query"}
               (thrown (fn [] (mutate! coll {:age 30} {:name "Eve"})))))
    (is (like? {:error/message "No index for query"}
               (thrown (fn [] (mutate! coll {:age 30} nil)))))
    ;; Wireable - converts to vector
    (is (like? vector? (->wire coll)))
    (let [wm-coll (collection (atom-source))]
      (mutate! wm-coll nil {:name "Alice"})
      (mutate! wm-coll nil {:name "Bob"})
      ;; wrap-mutable runs its own mutate-fn
      (let [owned (wrap-mutable
                    wm-coll
                    (fn [coll query value]
                      (mutate! coll query (assoc value :owner "u1"))))]
        ;; Reads delegate to inner collection
        (is (= 2 (count owned)))
        (is (= "Alice" (:name (get owned {:id 1}))))
        ;; Create injects :owner
        (is (= "u1" (:owner (mutate! owned nil {:name "Charlie"}))))
        ;; ->wire returns the wrapped collection
        (is (like? vector? (realize owned)))
        ;; Wrapping a lookup-only collection adds no Seqable/Counted
        (let [field-mut (wrap-mutable (lookup {:role :admin})
                                      (fn [_ q v] {:mutated [q v]}))]
          (is (false? (seqable? field-mut)))
          (is (= :admin (get field-mut :role)))
          (is (= {:role :admin} (realize field-mut)))
          (is (= {:mutated [nil {:x 1}]} (mutate! field-mut nil {:x 1})))
          ;; nil and nil never reach the mutate-fn
          (is (like? {:error/message "Invalid mutation"}
                     (thrown (fn [] (mutate! field-mut nil nil))))))))))

(deftest read-only-test
  (let [ro-coll (collection (atom-source))]
    (mutate! ro-coll nil {:name "Alice"})
    (mutate! ro-coll nil {:name "Bob"})
    (let [ro (read-only ro-coll)]
      ;; Read operations work
      (is (= 2 (count ro)))
      (is (= 2 (count (seq ro))))
      (is (= "Alice" (:name (get ro {:id 1}))))
      ;; ->wire returns the wrapped value
      (is (= {:a 1} (->wire (read-only {:a 1}))))
      ;; Wrapping a lookup-only collection adds no Seqable/Counted
      (let [ro-fields (read-only (lookup {:email "a@b.c"}))]
        (is (false? (seqable? ro-fields)))
        (is (= "a@b.c" (get ro-fields :email)))
        (is (= {:email "a@b.c"} (realize ro-fields)))))))

(deftest lookup-test
  (let [calls (atom 0)
        lazy (lookup {:cheap "fast"
                      :expensive (delay (swap! calls inc) "computed")})]
    ;; building it runs no delay
    (is (= 0 @calls))
    ;; ILookup access forces the delay
    (is (= "computed" (:expensive lazy)))
    ;; a missing key returns not-found
    (is (= "fallback" (get lazy :missing "fallback")))
    ;; ->wire forces each delay, and a delay runs once
    (is (= [{:cheap "fast" :expensive "computed"} 1] [(->wire lazy) @calls]))))

(deftest collection-test
  ;; Custom id-key works correctly
  (let [custom-src (atom-source {:id-key :uid})
        custom-coll (collection custom-src {:id-key :uid})]
    (create! custom-src {:name "Alice"})
    (is (= "Alice" (:name (get custom-coll {:uid 1}))))
    ;; Query by wrong key throws (not indexed)
    (is (like? {:error/message "No index for query"}
               (thrown (fn [] (get custom-coll {:id 1})))))))

(deftest find-by-query-test
  ;; Empty query validation
  (is (like? {:error/message "Empty query not allowed"}
             (thrown (fn [] (fetch (atom-source) {})))))
  ;; a query with the id: the item matches the other keys too
  (is (= [{:id 1 :owner "a"} nil nil]
         (map #(fetch (atom-source {:initial [{:id 1 :owner "a"}]}) %)
           [{:id 1 :owner "a"} {:id 1 :owner "b"} {:id 2}]))))

(deftest apply-mutation-test
  ;; an update keeps the id
  (is (= {1 {:id 1 :name "B"}}
         (transact! (atom-source {:initial [{:id 1 :name "A"}]})
                    [{:op :update :query {:id 1} :data {:id 99 :name "B"}}])))
  ;; Unknown op throws
  (is (like? {:error/message "Unknown mutation op"}
             (thrown (fn [] (transact! (atom-source) [{:op :invalid}]))))))

#?(:cljs nil
   :default (deftest AtomSource-test
              (let [src (atom-source {:initial [{:id 1 :name "A"}]})]
                ;; an update that changes a key of its query returns the updated item
                (is (= {:id 1 :name "B"} (update! src {:name "A"} {:name "B"})))
                ;; no item matches
                (is (= [nil false]
                       [(update! src {:id 9} {:name "C"})
                        (delete! src {:id 9})]))
                ;; threads that update one item lose no update
                (run! deref
                      (mapv (fn [t]
                              (future (dotimes [i 500]
                                        (update! src {:id 1} {[t i] true}))))
                        (range 4)))
                (is (= 2002 (count (fetch src {:id 1})))))))

(deftest AtomSource-test-2
  ;; Transactional Operations via transact! + snapshot
  (let [tx-src (atom-source)]
    ;; Multiple creates in one transaction - IDs should be sequential
    (transact! tx-src
               [{:op :create :data {:title "A"}}
                {:op :create :data {:title "B"}}
                {:op :create :data {:title "C"}}])
    (is (= '(1 2 3) (sort (keys (snapshot tx-src)))))
    ;; Mixed operations in one transaction
    (transact! tx-src
               [{:op :update :query {:id 1} :data {:title "A-updated"}}
                {:op :delete :query {:id 2}}])
    (is (= "A-updated" (:title (get (snapshot tx-src) 1))))
    (is (nil? (get (snapshot tx-src) 2)))))

#?(:cljs nil
   :default (deftest atom-source-test
              ;; Non-integer IDs rejected
              (is (= "Initial data keys must be integers"
                     (ex-message (try (atom-source {:initial {"a" {:id "a"}}})
                                      (catch Exception e e)))))))
