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
  {:examples {;; a refused read or write as a value
              [:forbidden "No"]
                (partial = {::error {:type :forbidden :message "No"}})}}
  [type message]
  {::error {:type type :message message}})

(defn error?
  "True when `v` is an `error` value."
  [v]
  ;; a sorted map compares its keys, and may throw on ::error
  (and (map? v) (not (sorted? v)) (contains? v ::error)))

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
