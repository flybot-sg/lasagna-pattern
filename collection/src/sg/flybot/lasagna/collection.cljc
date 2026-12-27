(ns sg.flybot.lasagna.collection
  "CRUD collection abstraction — wraps any data source in a uniform interface.

   Implement the DataSource protocol for your storage layer (database, API, etc.),
   then wrap it with `collection` to get ILookup, Seqable, Counted, Mutable, and
   Wireable. One DataSource, one Collection, then compose behavior with wrappers:

   - `read-only`     — disables mutations, delegates reads
   - `wrap-mutable`  — custom mutation logic (auth, ownership), delegates reads
   - `lookup`        — non-enumerable keyword->value ILookup with lazy delay support

   ## Basic Usage

   ```clojure
   ;; 1. Implement DataSource for your storage
   (defrecord MySource [conn]
     DataSource
     (fetch [_ query] ...)
     (list-all [_] ...)
     (create! [_ data] ...)
     (update! [_ query data] ...)
     (delete! [_ query] ...))

   ;; 2. Wrap in a Collection
   (def posts (collection (->MySource conn) {:id-key :post/id}))

   ;; 3. Use standard Clojure verbs
   (get posts {:post/id 3})           ; fetch by query (ILookup)
   (seq posts)                        ; list all (Seqable)
   (mutate! posts nil {:title \"New\"}) ; create
   (mutate! posts {:post/id 3} data)  ; update
   (mutate! posts {:post/id 3} nil)   ; delete
   (run-key posts [{:post/id 3} data]) ; a [query value] key runs mutate!

   ;; 4. Compose wrappers for different access levels
   (def public     (read-only posts))
   (def restricted (wrap-mutable posts auth-fn))
   ```

   For in-memory use, `atom-source` provides a built-in DataSource
   with auto-incrementing IDs and transactional batch mutations via
   `transact!` / `snapshot`."
  (:require [clojure.walk :as walk]))

;;=============================================================================
;; Protocols
;;=============================================================================

(defprotocol DataSource
  "Protocol for CRUD data source backends.

   Implement this for your storage layer (database, atom, API, etc.)."
  (fetch [this query]
    "Fetch the item that matches every key of the query map. Returns item
     or nil.")
  (list-all [this]
    "List all items. Returns sequence.")
  (create! [this data]
    "Create new item. Returns created item with any generated fields.")
  (update! [this query data]
    "Update the item `fetch` finds for query. Returns updated item or nil.")
  (delete! [this query]
    "Delete the item `fetch` finds for query. Returns true if deleted, false
     otherwise."))

(defprotocol Mutable
  "Protocol for collections that support CRUD mutations."
  (mutate! [coll query value]
    "Perform mutation based on query and value:
     - (mutate! coll nil data) -> CREATE
     - (mutate! coll query data) -> UPDATE
     - (mutate! coll query nil) -> DELETE
     An update returns nil, and a delete false, only when no item matched:
     `run-key` then answers :not-found."))

(defprotocol Wireable
  "A value that turns into Clojure data to go over the wire. `realize`
   converts each one in a value."
  (->wire [this]
    "This value as Clojure data, which may hold other Wireable values."))

#?(:clj
   (def ^:private class-satisfies?
     "True when an instance of `cls` satisfies `protocol`. Each `extend`
      makes a new `protocol` value, so a type extended after a check misses
      the cache."
     (memoize
      (fn [protocol cls]
        (boolean (or (and cls (.isAssignableFrom ^Class (:on-interface protocol) cls))
                     (contains? (:impls protocol) cls)
                     (some (:impls protocol) (supers cls))))))))

(defn realize
  "Convert each Wireable in `x` with `->wire`, at any depth. Convert each
   Wireable that `->wire` returns too."
  [x]
  (walk/prewalk (fn [v]
                  (if #?(:clj (class-satisfies? Wireable (class v))
                         :default (satisfies? Wireable v))
                    (recur (->wire v))
                    v))
                x))

^:rct/test
(comment
  ;; converts what ->wire returns, and each Wireable inside it
  (deftype Box [v] Wireable (->wire [_] v))
  (realize {:a (->Box (->Box [1 (->Box 2)]))}) ;=> {:a [1 2]}

  ;; a type extended after a check, and a type extended through its interface
  (definterface Shaped)
  (deftype Square [] Shaped)
  (deftype Later [])
  (map #(instance? Later %) (realize [(->Later)])) ;=> [true]
  (extend-type Later Wireable (->wire [_] :later))
  (extend-type Shaped Wireable (->wire [_] :shape))
  (realize [(->Later) (->Square) nil]) ;=> [:later :shape nil]
  )

(defprotocol TxSource
  "Protocol for transactional data sources.

   Extends DataSource concept with ability to apply multiple mutations
   atomically and snapshot state for querying."
  (snapshot [this]
    "Get immutable snapshot of current state for querying.")
  (transact! [this mutations]
    "Apply mutations atomically. Returns snapshot after mutations.

     Each mutation is a map:
     {:op :create | :update | :delete
      :query map (for update/delete)
      :data map (for create/update)}

     All mutations succeed or none do."))

;;=============================================================================
;; Errors
;;=============================================================================

(defn error
  "A refused read or write as a value, returned in place of data."
  [type message]
  {::error {:type type :message message}})

(defn error?
  "True when `v` is an `error` value."
  [v]
  ;; a sorted map compares its keys, and may throw on ::error
  (and (map? v) (not (sorted? v)) (contains? v ::error)))

^:rct/test
(comment
  ;; a refused read or write as a value
  (error :forbidden "No") ;=> {::error {:type :forbidden :message "No"}}

  ;; a plain :error key is data
  (map error? [(error :forbidden "No") {:error {:type :forbidden}} (sorted-map "a" 1) nil])
  ;=> [true false false false]
  )

;;=============================================================================
;; Writes
;;=============================================================================

(defn write-op
  "The write `(mutate! coll query value)` makes: :create for a nil query,
   :delete for a nil value, :update for neither, nil for both."
  [query value]
  (cond
    (nil? query) (when (some? value) :create)
    (nil? value) :delete
    :else :update))

^:rct/test
(comment
  ;; a nil query, a nil value, neither, both
  (map #(apply write-op %) [[nil {:a 1}] [{:id 1} nil] [{:id 1} {:a 1}] [nil nil]])
  ;=> [:create :delete :update nil]
  )

(defn- checked-op
  [query value]
  (or (write-op query value)
      (throw (ex-info "Invalid mutation" {:query query :value value}))))

(defn write-key?
  "True when lookup key `k` is a write key: a vector [query value] of maps
   or nils, not both nil."
  [k]
  (and (vector? k)
       (= 2 (count k))
       (every? (some-fn nil? map?) k)
       (some? (apply write-op k))))

^:rct/test
(comment
  ;; a vector of two maps or nils, not both nil
  (map write-key? [[nil {:a 1}] '(nil {:a 1}) [{:id 1}] [1 2] [nil nil]])
  ;=> [true false false false false]
  )

(defn run-key
  "Run the key `k` of a pattern on `coll`: `mutate!` for a write key, `get`
   for any other. A write returns a :not-found `error` when `coll` is nil or
   no item matches its query, and a :forbidden one when `coll` is not
   Mutable."
  [coll k]
  (cond
    (not (write-key? k)) (get coll k)
    (nil? coll) (error :not-found "No collection to write to")
    (satisfies? Mutable coll) (or (apply mutate! coll k)
                                  (when (first k) (error :not-found "No item for query")))
    :else (error :forbidden "Collection is read-only")))

^:rct/test
(comment
  (def wk (collection (atom-source)))

  ;; a write key runs mutate! on a Mutable collection
  (run-key wk [nil {:name "Carol"}]) ;=>> {:id 1 :name "Carol"}

  ;; a write key on what is not Mutable returns an error
  (::error (run-key (read-only wk) [nil {:name "Eve"}])) ;=>> {:type :forbidden}

  ;; a write key on nil
  (::error (run-key nil [nil {:name "Eve"}])) ;=>> {:type :not-found}

  ;; an update or a delete of no item; a create that returns nil did write
  (map #(:type (::error (run-key wk [{:id 99} %]))) [{:name "Eve"} nil]) ;=> [:not-found :not-found]
  (run-key (wrap-mutable wk (constantly nil)) [nil {:name "Eve"}]) ;=> nil

  ;; any other key goes to get
  (run-key wk {:id 1}) ;=>> {:name "Carol"}
  )

;;=============================================================================
;; Collection Type
;;=============================================================================

(defn- refuse-query
  "Throws for a query of the client that no collection answers. The ex-data
   is an `error`."
  [message data]
  (throw (ex-info message (merge (error :invalid-query message) data))))

(defn- check-query
  "Throws unless `query` is a map with the id key, or the keys of an index."
  [id-key indexes query]
  (cond
    (not (map? query))
    (refuse-query "A query is a map" {:query query})

    (empty? query)
    (refuse-query "Empty query not allowed" {:query query})

    (not (or (contains? query id-key) (some #(= (set (keys query)) %) indexes)))
    (refuse-query "No index for query" {:query query :available-indexes indexes})))

(defn- lookup-by-query
  "Core lookup logic shared by CLJ and CLJS implementations."
  [data-source id-key indexes query not-found]
  (check-query id-key indexes query)
  (or (fetch data-source query) not-found))

^:rct/test
(comment
  (def empty-coll (collection (atom-source)))

  ;; a key that is not a map, a write key included: get only reads
  (get empty-coll [nil {:name "Dan"}])
  ;throws=>> {:error/message "A query is a map"}

  ;; Empty query validation
  (get empty-coll {})
  ;throws=>> {:error/message "Empty query not allowed"}
  )

(deftype Collection [data-source id-key indexes]
  #?@(:cljs
      [ILookup
       (-lookup [this query]
                (-lookup this query nil))
       (-lookup [_ query not-found]
                (lookup-by-query data-source id-key indexes query not-found))

       ISeqable
       (-seq [_]
             (seq (list-all data-source)))

       ICounted
       (-count [_]
               (count (list-all data-source)))]

      :default
      [clojure.lang.ILookup
       (valAt [this query]
              (.valAt this query nil))
       (valAt [_ query not-found]
              (lookup-by-query data-source id-key indexes query not-found))

       clojure.lang.Seqable
       (seq [_]
            (seq (list-all data-source)))

       clojure.lang.Counted
       (count [_]
              (count (list-all data-source)))]))

(extend-type Collection
  Mutable
  (mutate! [coll query value]
    (let [ds (.-data-source coll)
          op (checked-op query value)]
      (when-not (= :create op)
        (check-query (.-id-key coll) (.-indexes coll) query))
      (case op
        :create (create! ds value)
        :update (update! ds query value)
        :delete (delete! ds query))))

  Wireable
  (->wire [coll]
    (vec (seq coll))))

^:rct/test
(comment
  ;; Collection with atom-source
  (def coll (collection (atom-source) {:indexes #{#{:id} #{:name}}}))

  ;; CREATE via mutate!
  (:id (mutate! coll nil {:name "Alice"})) ;=> 1
  (mutate! coll nil {:name "Bob"})

  ;; READ via ILookup
  (:name (get coll {:id 1})) ;=> "Alice"
  (:name (get coll {:name "Bob"})) ;=> "Bob"

  ;; LIST via seq
  (count (seq coll)) ;=> 2

  ;; UPDATE
  (:name (mutate! coll {:id 1} {:name "Alice Updated"}))
  ;=> "Alice Updated"

  ;; DELETE
  (mutate! coll {:id 2} nil) ;=> true
  (count coll) ;=> 1

  ;; a write refuses the queries a read refuses
  (mutate! coll {:age 30} {:name "Eve"})
  ;throws=>> {:error/message "No index for query"}
  (mutate! coll {:age 30} nil)
  ;throws=>> {:error/message "No index for query"}

  ;; Wireable - converts to vector
  (->wire coll) ;=>> vector?
  )

;;=============================================================================
;; Read-Only Wrapper
;;=============================================================================

(deftype ReadOnly [coll]
  #?@(:cljs
      [ILookup
       (-lookup [_ query]
                (get coll query))
       (-lookup [_ query not-found]
                (get coll query not-found))

       ISeqable
       (-seq [_]
             (seq coll))

       ICounted
       (-count [_]
               (count coll))]

      :default
      [clojure.lang.ILookup
       (valAt [_ query]
              (get coll query))
       (valAt [_ query not-found]
              (get coll query not-found))

       clojure.lang.Seqable
       (seq [_]
            (seq coll))

       clojure.lang.Counted
       (count [_]
              (count coll))]))

(extend-type ReadOnly
  Wireable
  (->wire [this]
    (.-coll this)))

(deftype ReadOnlyLookup [coll]
  #?@(:cljs
      [ILookup
       (-lookup [_ query]
                (get coll query))
       (-lookup [_ query not-found]
                (get coll query not-found))]

      :default
      [clojure.lang.ILookup
       (valAt [_ query]
              (get coll query))
       (valAt [_ query not-found]
              (get coll query not-found))]))

(extend-type ReadOnlyLookup
  Wireable
  (->wire [this]
    (.-coll this)))

(defn read-only
  "Wrap a collection to make it read-only.

   Delegates ILookup. `->wire` returns `coll`. Implements Seqable and
   Counted only when `coll` implements them, so wrapping a lookup-only
   collection produces a lookup-only wrapper. Never implements Mutable, so
   `run-key` refuses a write key.

   Use this for public API endpoints where reads are allowed but writes
   should be gated behind authentication.

   Example:
   ```clojure
   (def posts (collection (atom-source)))
   (def public-posts (read-only posts))

   (seq public-posts)           ; works
   (get public-posts {:id 1})   ; works
   (mutate! public-posts ...)   ; throws - Mutable not implemented
   ```"
  [coll]
  (if (seqable? coll)
    (->ReadOnly coll)
    (->ReadOnlyLookup coll)))

^:rct/test
(comment
  (def ro-coll (collection (atom-source)))
  (mutate! ro-coll nil {:name "Alice"})
  (mutate! ro-coll nil {:name "Bob"})

  (def ro (read-only ro-coll))

  ;; Read operations work
  (count ro) ;=> 2
  (count (seq ro)) ;=> 2
  (:name (get ro {:id 1})) ;=> "Alice"

  ;; ->wire returns the wrapped value
  (->wire (read-only {:a 1})) ;=> {:a 1}

  ;; Wrapping a lookup-only collection adds no Seqable/Counted
  (def ro-fields (read-only (lookup {:email "a@b.c"})))
  (seqable? ro-fields) ;=> false
  (get ro-fields :email) ;=> "a@b.c"
  (realize ro-fields) ;=> {:email "a@b.c"}
  )

;;=============================================================================
;; Field Lookup (non-enumerable keyword-keyed resources)
;;=============================================================================

(defn- deref-if-delay
  "Deref delays, pass other values through."
  [v]
  (if (delay? v) @v v))

(deftype FieldLookup [field-map]
  #?@(:cljs
      [ILookup
       (-lookup [this k]
                (-lookup this k nil))
       (-lookup [_ k not-found]
                (let [v (get field-map k ::not-found)]
                  (if (= v ::not-found) not-found (deref-if-delay v))))]

      :default
      [clojure.lang.ILookup
       (valAt [this k]
              (.valAt this k nil))
       (valAt [_ k not-found]
              (let [v (get field-map k ::not-found)]
                (if (= v ::not-found) not-found (deref-if-delay v))))]))

(extend-type FieldLookup
  Wireable
  (->wire [this]
    (persistent!
     (reduce-kv (fn [m k v] (assoc! m k (deref-if-delay v)))
                (transient {})
                (.-field-map this)))))

(defn lookup
  "Create an ILookup + Wireable from a keyword->value map.

   Delay values are dereferenced transparently on access.
   `->wire` produces a plain map with all delays forced.

   Use for non-enumerable resources where fields come from
   multiple sources with different costs:

   ```clojure
   (lookup {:id    user-id                          ; cheap — used as-is
            :email (:email session)                  ; cheap — used as-is
            :slug  (delay (db-lookup conn user-id))  ; expensive — computed once
            :roles (or (:roles session) #{})})       ; cheap — used as-is
   ```

   Delays are shared between ILookup and ->wire — a DB query
   runs at most once regardless of access path."
  [field-map]
  (->FieldLookup field-map))

^:rct/test
(comment
  (def calls (atom 0))
  (def lazy (lookup {:cheap "fast" :expensive (delay (swap! calls inc) "computed")}))

  ;; building it runs no delay
  @calls ;=> 0

  ;; ILookup access forces the delay
  (:expensive lazy) ;=> "computed"

  ;; a missing key returns not-found
  (get lazy :missing "fallback") ;=> "fallback"

  ;; ->wire forces each delay, and a delay runs once
  [(->wire lazy) @calls] ;=> [{:cheap "fast" :expensive "computed"} 1]
  )

;;=============================================================================
;; Mutable Wrapper
;;=============================================================================

(deftype MutableWrapper [coll mutate-fn]
  #?@(:cljs
      [ILookup
       (-lookup [_ query]
                (get coll query))
       (-lookup [_ query not-found]
                (get coll query not-found))

       ISeqable
       (-seq [_]
             (seq coll))

       ICounted
       (-count [_]
               (count coll))]

      :default
      [clojure.lang.ILookup
       (valAt [_ query]
              (get coll query))
       (valAt [_ query not-found]
              (get coll query not-found))

       clojure.lang.Seqable
       (seq [_]
            (seq coll))

       clojure.lang.Counted
       (count [_]
              (count coll))]))

(extend-type MutableWrapper
  Mutable
  (mutate! [this query value]
    (checked-op query value)
    ((.-mutate-fn this) (.-coll this) query value))

  Wireable
  (->wire [this]
    (.-coll this)))

(deftype MutableLookupWrapper [coll mutate-fn]
  #?@(:cljs
      [ILookup
       (-lookup [_ query]
                (get coll query))
       (-lookup [_ query not-found]
                (get coll query not-found))]

      :default
      [clojure.lang.ILookup
       (valAt [_ query]
              (get coll query))
       (valAt [_ query not-found]
              (get coll query not-found))]))

(extend-type MutableLookupWrapper
  Mutable
  (mutate! [this query value]
    (checked-op query value)
    ((.-mutate-fn this) (.-coll this) query value))

  Wireable
  (->wire [this]
    (.-coll this)))

(defn wrap-mutable
  "Wrap a collection with custom mutation logic, delegating reads.

   mutate-fn receives (coll query value) and should return:
   - For create (nil query, some value): the created item
   - For update (some query, some value): the updated item
   - For delete (some query, nil value): true/false
   - For errors: `(error type message)`
   `mutate!` with a nil query and a nil value throws before mutate-fn runs.

   Reads delegate to the inner collection. `->wire` returns it. Seqable and
   Counted are implemented only when `coll` implements them, so wrapping
   a lookup-only collection produces a lookup-only wrapper. Use this to
   add authorization, ownership checks, or field injection without
   reimplementing the full deftype boilerplate.

   Example:
   ```clojure
   (def member-posts
     (wrap-mutable posts
       (fn [posts query value]
         (if (owns? user-id query)
           (mutate! posts query value)
           (error :forbidden \"Not yours\")))))
   ```"
  [coll mutate-fn]
  (if (seqable? coll)
    (->MutableWrapper coll mutate-fn)
    (->MutableLookupWrapper coll mutate-fn)))

^:rct/test
(comment
  (def wm-coll (collection (atom-source)))
  (mutate! wm-coll nil {:name "Alice"})
  (mutate! wm-coll nil {:name "Bob"})

  ;; wrap-mutable runs its own mutate-fn
  (def owned (wrap-mutable wm-coll
                           (fn [coll query value]
                             (mutate! coll query (assoc value :owner "u1")))))

  ;; Reads delegate to inner collection
  (count owned) ;=> 2
  (:name (get owned {:id 1})) ;=> "Alice"

  ;; Create injects :owner
  (:owner (mutate! owned nil {:name "Charlie"})) ;=> "u1"

  ;; ->wire returns the wrapped collection
  (realize owned) ;=>> vector?

  ;; Wrapping a lookup-only collection adds no Seqable/Counted
  (def field-mut (wrap-mutable (lookup {:role :admin})
                               (fn [_ q v] {:mutated [q v]})))
  (seqable? field-mut) ;=> false
  (get field-mut :role) ;=> :admin
  (realize field-mut) ;=> {:role :admin}
  (mutate! field-mut nil {:x 1}) ;=> {:mutated [nil {:x 1}]}

  ;; nil and nil never reach the mutate-fn
  (mutate! field-mut nil nil)
  ;throws=>> {:error/message "Invalid mutation"}
  )

;;=============================================================================
;; Constructor
;;=============================================================================

(defn collection
  "Create a Collection wrapping a DataSource.

   Options:
   - :id-key  - Primary key field (default :id). Must match data-source config.
   - :indexes - Set of indexed field sets for queries.
                Default: #{#{<id-key>}} (primary key only)
                Example: #{#{:id} #{:author} #{:status :type}}

   The collection implements:
   - ILookup: (get coll {:id 3}) -> fetch by query
   - Seqable: (seq coll) -> list all
   - Counted: (count coll) -> count all
   - Mutable: (mutate! coll query value) -> create/update/delete
   - Wireable: automatically serializes to vector for wire format"
  ([data-source]
   (collection data-source {}))
  ([data-source {:keys [id-key indexes]}]
   (let [id-key (or id-key :id)
         indexes (or indexes #{#{id-key}})]
     (->Collection data-source id-key indexes))))

^:rct/test
(comment
  ;; Custom id-key works correctly
  (def custom-src (atom-source {:id-key :uid}))
  (def custom-coll (collection custom-src {:id-key :uid}))
  (create! custom-src {:name "Alice"})
  (:name (get custom-coll {:uid 1})) ;=> "Alice"

  ;; Query by wrong key throws (not indexed)
  (get custom-coll {:id 1})
  ;throws=>> {:error/message "No index for query"}
  )

;;=============================================================================
;; Atom-backed Transactional Source
;;=============================================================================

(defn- matches-query?
  "Check if item matches all key-value pairs in query."
  [item query]
  (every? (fn [[k v]] (= (get item k) v)) query))

(defn- find-by-query
  "Find first item in db matching query. Looks up by id-key first if present."
  [db id-key query]
  (when (empty? query)
    (refuse-query "Empty query not allowed" {:query query}))
  (if-let [id (get query id-key)]
    (let [item (get db id)]
      (when (matches-query? item query) item))
    (first (filter #(matches-query? % query) (vals db)))))

^:rct/test
(comment
  ;; Empty query validation
  (fetch (atom-source) {})
  ;throws=>> {:error/message "Empty query not allowed"}

  ;; a query with the id: the item matches the other keys too
  (map #(fetch (atom-source {:initial [{:id 1 :owner "a"}]}) %)
       [{:id 1 :owner "a"} {:id 1 :owner "b"} {:id 2}])
  ;=> [{:id 1 :owner "a"} nil nil]
  )

(defn- apply-mutation
  "Apply a single mutation to db state. Pure function for use in swap!.
   For :create, next-id is the pre-computed ID (computed outside swap!)."
  [db id-key next-id {:keys [op query data]}]
  (case op
    :create (assoc db next-id (assoc data id-key next-id))
    :update (if-let [item (find-by-query db id-key query)]
              (let [id (get item id-key)]
                (assoc db id (assoc (merge item data) id-key id)))
              db)
    :delete (if-let [item (find-by-query db id-key query)]
              (dissoc db (get item id-key))
              db)
    (throw (ex-info "Unknown mutation op" {:op op :valid-ops #{:create :update :delete}}))))

^:rct/test
(comment
  ;; an update keeps the id
  (transact! (atom-source {:initial [{:id 1 :name "A"}]})
             [{:op :update :query {:id 1} :data {:id 99 :name "B"}}])
  ;=> {1 {:id 1 :name "B"}}

  ;; Unknown op throws
  (transact! (atom-source) [{:op :invalid}])
  ;throws=>> {:error/message "Unknown mutation op"}
  )

(defrecord AtomSource [db-atom id-key id-counter]
  DataSource
  (fetch [_ query]
    (find-by-query @db-atom id-key query))

  (list-all [_]
    (sort-by id-key (vals @db-atom)))

  (create! [_ data]
    (let [id (swap! id-counter inc)]
      (get (swap! db-atom apply-mutation id-key id {:op :create :data data}) id)))

  (update! [_ query data]
    (let [[old new] (swap-vals! db-atom apply-mutation id-key nil
                                {:op :update :query query :data data})]
      (when-let [item (find-by-query old id-key query)]
        (get new (get item id-key)))))

  (delete! [_ query]
    (let [[old new] (swap-vals! db-atom apply-mutation id-key nil
                                {:op :delete :query query})]
      (not= (count old) (count new))))

  TxSource
  (snapshot [_]
    @db-atom)

  (transact! [_ mutations]
    ;; Pre-compute IDs for all creates BEFORE swap! to ensure atomicity.
    (let [create-count (count (filter #(= :create (:op %)) mutations))
          start-id (- (swap! id-counter + create-count) create-count)]
      (swap! db-atom
             (fn [db]
               (first
                (reduce (fn [[db next-id] mut]
                          [(apply-mutation db id-key next-id mut)
                           (if (= :create (:op mut)) (inc next-id) next-id)])
                        [db (inc start-id)]
                        mutations)))))))

^:rct/test
(comment
  (def src (atom-source {:initial [{:id 1 :name "A"}]}))

  ;; an update that changes a key of its query returns the updated item
  (update! src {:name "A"} {:name "B"}) ;=> {:id 1 :name "B"}

  ;; no item matches
  [(update! src {:id 9} {:name "C"}) (delete! src {:id 9})] ;=> [nil false]

  ;; threads that update one item lose no update
  (run! deref (mapv (fn [t] (future (dotimes [i 500] (update! src {:id 1} {[t i] true}))))
                    (range 4)))
  (count (fetch src {:id 1})) ;=> 2002
  )

^:rct/test
(comment
  ;; Transactional Operations via transact! + snapshot
  (def tx-src (atom-source))

  ;; Multiple creates in one transaction - IDs should be sequential
  (transact! tx-src
             [{:op :create :data {:title "A"}}
              {:op :create :data {:title "B"}}
              {:op :create :data {:title "C"}}])
  (sort (keys (snapshot tx-src))) ;=> '(1 2 3)

  ;; Mixed operations in one transaction
  (transact! tx-src
             [{:op :update :query {:id 1} :data {:title "A-updated"}}
              {:op :delete :query {:id 2}}])
  (:title (get (snapshot tx-src) 1)) ;=> "A-updated"
  (get (snapshot tx-src) 2) ;=> nil
  )

(defn atom-source
  "Create an atom-backed transactional data source.

   Implements both DataSource (for individual CRUD) and TxSource
   (for atomic batch mutations).

   Options:
   - :id-key - Primary key field (default :id)
   - :initial - Initial data as map {id -> item} or vector [item ...]

   Note: IDs must be positive integers. Auto-generated IDs start from 1
   and increment. If providing initial data, all keys must be integers.

   Examples:
   ```clojure
   (def src (atom-source))
   (def src (atom-source {:id-key :user-id}))
   (def src (atom-source {:initial {1 {:id 1 :name \"Alice\"}}}))
   (def src (atom-source {:initial [{:id 10 :name \"Bob\"}]}))
   ```"
  ([] (atom-source {}))
  ([{:keys [id-key initial] :or {id-key :id}}]
   (let [init-map (cond
                    (nil? initial) {}
                    (map? initial) initial
                    (sequential? initial) (into {} (map (juxt id-key identity) initial))
                    :else {})
         _ (when (seq init-map)
             (when-not (every? integer? (keys init-map))
               (throw (ex-info "Initial data keys must be integers"
                               {:keys (keys init-map)
                                :hint "atom-source uses auto-incrementing integer IDs"}))))
         max-id (if (seq init-map)
                  (apply max (keys init-map))
                  0)]
     (->AtomSource (atom init-map) id-key (atom max-id)))))

^:rct/test
(comment
  ;; Non-integer IDs rejected
  (ex-message
   (try (atom-source {:initial {"a" {:id "a"}}})
        (catch Exception e e))) ;=> "Initial data keys must be integers"
  )
