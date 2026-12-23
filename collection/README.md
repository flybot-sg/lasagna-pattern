# collection

[![lasagna-collection](https://img.shields.io/clojars/v/sg.flybot/lasagna-collection.svg)](https://clojars.org/sg.flybot/lasagna-collection) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

CRUD collection abstraction that wraps any data source in a uniform `ILookup + Seqable + Mutable` interface.

## Rationale

Databases, APIs and in-memory maps each have their own interface. A collection gives them one:

- **`get` and `seq`**: a collection implements `ILookup` and `Seqable`, so any code that reads a map reads it.
- **One DataSource, many access levels**: write the storage once, then stack wrappers (`read-only`, `wrap-mutable`, `validated`) for each role.
- **Patterns**: a pattern reads a collection by key, as any `ILookup`.

```clojure
(def posts (coll/collection (->MyDataSource conn) {:id-key :post/id}))

(def public     (coll/read-only posts))                           ; no writes
(def restricted (coll/wrap-mutable posts ownership-check))        ; your write logic
(def checked    (coll-malli/validated restricted schemas))        ; Malli checks each write
posts                                                             ; no restriction
```

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-collection {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-collection "RELEASE"]
```

The only required dependency is `org.clojure/clojure`. Add `metosin/malli` to use [`validated`](#validated) and [`lookup-key-schema`](#lookup-key-schema). The core namespace runs on [ClojureCLR](https://github.com/clojure/clojure-clr). Malli has no CLR port, so `validated`, `lookup-key-schema` and `sample` do not.

## Quick Start

### With atom-source (in-memory)

```clojure
(require '[sg.flybot.pullable.collection :as coll])

(def src (coll/atom-source))
(def items (coll/collection src))

;; Clojure's own functions read it
(seq items)          ;=> nil
(get items {:id 1})  ;=> nil

;; mutate! writes
(coll/mutate! items nil {:name "Alice"})    ;=> {:name "Alice", :id 1}, create
(coll/mutate! items {:id 1} {:name "Bob"})  ;=> {:name "Bob", :id 1}, update
(coll/mutate! items {:id 1} nil)            ;=> true, delete
```

### With initial data

```clojure
(def users-src
  (coll/atom-source
   {:initial [{:id 1 :name "Alice"}
              {:id 2 :name "Bob"}]}))

(def users (coll/collection users-src))
(count users)  ;=> 2
```

### Custom DataSource (e.g., Datahike)

Implement the `DataSource` protocol for your storage:

```clojure
(defrecord MyDataSource [conn]
  coll/DataSource
  (fetch [_ query] ...)         ; query is a map, e.g. {:post/id 3}; the item or nil
  (list-all [_] ...)            ; a seq of all items
  (create! [_ data] ...)        ; the created item, with its generated id
  (update! [_ query data] ...)  ; the updated item, or nil
  (delete! [_ query] ...))      ; true when it deleted, else false

(def posts (coll/collection (->MyDataSource conn)
                            {:id-key  :post/id
                             :indexes #{#{:post/id}}}))
```

`create!` and `update!` return the whole item, in the shape `fetch` returns: the client gets it back from a write. See [examples/flybot-site/.../db/post.cljc](../examples/flybot-site/src/sg/flybot/flybot_site/server/system/db/post.cljc) for a Datahike implementation.

Create the DataSource and its collection once. Build per request only the wrappers that need the request, such as an ownership check for the current user.

## Protocols

`DataSource` is [above](#custom-datasource-eg-datahike). `Mutable` has one method, `mutate!`, which the [Quick Start](#with-atom-source-in-memory) shows. `Collection` and `wrap-mutable` implement it.

### Wireable

Wire serialization protocol for Transit/EDN encoding. Converts custom types to plain Clojure data for HTTP transport.

```clojure
(defprotocol Wireable
  (->wire [this] "Convert to serializable Clojure data."))
```

Collections serialize to vectors. Custom types implement their own conversion:

```clojure
;; a lookup that cannot list its items serializes as nil
(reify coll/Wireable
  (->wire [_] nil))
```

### TxSource

`transact!` runs a batch of writes: all of them or none. It returns the snapshot after them. `snapshot` returns the current state. `atom-source` implements it.

```clojure
(def src (coll/atom-source))

(coll/transact! src
  [{:op :create :data {:title "Post 1"}}
   {:op :create :data {:title "Post 2"}}
   {:op :update :query {:id 1} :data {:title "Updated"}}
   {:op :delete :query {:id 2}}])
;=> {1 {:title "Updated", :id 1}}
```

## Errors

A wrapper refuses a read or a write by returning an error value in place of the data. `error` makes one. `error?` checks for one. A plain `:error` key is data.

```clojure
(coll/error :forbidden "Not yours") ;=> {::coll/error {:type :forbidden :message "Not yours"}}
```

## Write keys

A write key `[query value]` holds the arguments of `mutate!`. `lookup-key` runs it: `mutate!` on a `Mutable` collection, a `:not-found` error on nil, a `:forbidden` error on any other. An update or a delete that matches no item is a `:not-found` error too. It passes any other key to `get`, which only reads.

```clojure
(def items (coll/collection (coll/atom-source)))

(coll/lookup-key items [nil {:name "Alice"}])     ;=> {:name "Alice", :id 1}
(coll/lookup-key items [{:id 1} {:name "Bob"}])   ;=> {:name "Bob", :id 1}
(coll/lookup-key items {:id 1})                   ;=> {:name "Bob", :id 1}, as get
(coll/lookup-key items [{:id 1} nil])             ;=> true

(coll/lookup-key (coll/read-only items) [{:id 1} nil])
;=> {::coll/error {:type :forbidden :message "Collection is read-only"}}
```

`write-key?` checks for a write key. `write-op` names its write: `:create`, `:update` or `:delete`.

## Wrappers

### read-only

Reads go to the inner collection. Writes are not possible:

```clojure
(def public (coll/read-only posts))

(seq public)                ; reads posts
(get public {:post/id 1})   ; reads posts
(coll/mutate! public nil {:title "New"})
;; throws: the wrapper does not implement Mutable
```

### wrap-mutable

Each write calls your function with the inner collection, the query and the value. Reads go to the inner collection:

```clojure
(def restricted
  (coll/wrap-mutable posts
    (fn [inner query value]
      (cond
        ;; CREATE: inject author
        (and (nil? query) (some? value))
        (coll/mutate! inner nil (assoc value :author current-user))

        ;; UPDATE/DELETE: check ownership
        (some? query)
        (if (owns? current-user query)
          (coll/mutate! inner query value)
          (coll/error :forbidden "Not yours"))))))

(seq restricted)                                ; reads posts
(get restricted {:post/id 1})                   ; reads posts
(coll/mutate! restricted nil {:title "New"})    ; calls the function
```

### validated

Malli checks each write before the inner collection gets it. Requires `metosin/malli`. The map has one key per operation, and an operation it leaves out is refused:

| Key | Takes | Allows |
|-----|-------|--------|
| `:create` | the schema of the value | `[nil value]` |
| `:update` | `[query value]`, the schema of each | `[query value]` |
| `:delete` | the schema of the query | `[query nil]` |

Write the value schemas as closed subsets of the entity schema.

```clojure
(require '[sg.flybot.pullable.collection.malli :as coll-malli])

(def PostQuery  [:map {:closed true} [:post/id :int]])
(def PostCreate [:map {:closed true} [:title :string] [:content :string]])
(def PostUpdate [:map {:closed true} [:title {:optional true} :string]
                                     [:content {:optional true} :string]])

(def checked
  (coll-malli/validated restricted
    {:create PostCreate
     :update [PostQuery PostUpdate]}))

(coll/mutate! checked nil {:title "New" :content "..."})   ; calls restricted
(coll/mutate! checked nil {:title "New"})                  ;=> (coll/error :invalid-mutation "[nil {:content [\"missing required key\"]}]")
(coll/mutate! checked {:post/id "1"} {:title "x"})         ;=> (coll/error :invalid-mutation "[#:post{:id [\"should be an integer\"]}]")
(coll/mutate! checked {:post/id 1} nil)                    ;=> (coll/error :invalid-mutation "[\"not allowed\"]")
```

On invalid input, `validated` returns `(coll/error :invalid-mutation <humanized>)` and does not call the inner collection. Put it outermost, so it checks the client's input before another wrapper adds server-side fields.

### lookup-key-schema

`lookup-key-schema` takes the same map, with one more key, `:read`, the schema of the query of a read. It returns the Malli schema of the keys that a pattern may use on the collection:

```clojure
(def PostKey
  (coll-malli/lookup-key-schema
    {:read   PostQuery                ; {:post/id 1}
     :create PostCreate               ; [nil {:title "New" :content "..."}]
     :update [PostQuery PostUpdate]   ; [{:post/id 1} {:title "Updated"}]
     :delete PostQuery}))             ; [{:post/id 1} nil]

;; the schema has a branch per operation
[:multi {:dispatch ...}
 [:read   PostQuery]
 [:create [:tuple :nil PostCreate]]
 [:update [:tuple PostQuery PostUpdate]]
 [:delete [:tuple PostQuery :nil]]]
```

`[:vector Post]` is the schema of a list of posts. Its `:ilookup` property adds the keys it also takes, so the reads and writes of a pattern are checked before they run:

```clojure
[:vector {:ilookup PostKey} Post]
```

`PostKey` and `Post` are separate. A field only `PostKey` declares, such as a password, is written and never read back. A field only `Post` declares is read-only.

`validated` checks a call to `mutate!`. `lookup-key-schema` checks a pattern.

### wire-form

`wire-form` turns a Malli schema into data that a client can compile. On CLJ, a loaded `collection.malli` also makes each Malli schema `Wireable`, so `remote` can serve it. On CLJS, call `wire-form`.

### lookup

A map you can read but not list, where some fields are cheap and some cost a query:

```clojure
(def info (coll/lookup {:id     42
                        :name   "Alice"
                        :stats  (delay (expensive-db-query conn 42))}))  ; lazy

(:id info)          ;=> 42
(:stats info)       ; runs expensive-db-query, once
(coll/->wire info)  ;=> {:id 42, :name "Alice", :stats {...}}
```

`get` and `->wire` deref a delay. They share it, so the query runs at most once.

`lookup` takes keys of any type, from a fixed map. To compute the value from the key, such as a post's history from `{:post/id 3}`, `reify` `ILookup` and `Wireable`:

```clojure
(defn history-lookup [conn]
  (reify
    clojure.lang.ILookup
    (valAt [_ query]
      (when-let [id (:post/id query)]
        (post-history @conn id)))
    (valAt [this q nf] (or (.valAt this q) nf))

    coll/Wireable
    (->wire [_] nil)))   ; cannot be enumerated, so it serializes as nil
```

## Collection Options

```clojure
(coll/collection data-source
  {:id-key  :post/id                ; primary key field (default :id)
   :indexes #{#{:post/id}           ; the key sets a query may use
              #{:post/author}}})    ; allows (get coll {:post/author "alice"})
```

`get` throws on a key that is not a map, and on a query that holds no index and no `id-key`.

## Public API

| Function | Signature | Description |
|----------|-----------|-------------|
| `collection` | `[src]` or `[src opts]` | A Collection over a DataSource |
| `atom-source` | `[]` or `[opts]` | An atom-backed DataSource and TxSource |
| `read-only` | `[coll]` | `coll` without writes |
| `wrap-mutable` | `[coll mutate-fn]` | `coll` with `mutate-fn` for writes |
| `validated` | `[target schemas]` | `target` with a Malli check on each write (`sg.flybot.pullable.collection.malli`) |
| `lookup-key-schema` | `[schemas]` | Malli schema of the keys `lookup-key` takes, from a schema per operation (`sg.flybot.pullable.collection.malli`) |
| `lookup-key` | `[coll k]` | `mutate!` for a write key, `get` for any other key |
| `write-key?` | `[k]` | True for a write key `[query value]` |
| `write-op` | `[query value]` | `:create`, `:update`, `:delete`, or nil for nil nil |
| `error` | `[type message]` | Error value a wrapper returns to refuse a read or a write |
| `error?` | `[v]` | True for an `error` value |
| `lookup` | `[field-map]` | An ILookup and Wireable over a map, which derefs delays |
| `mutate!` | `[coll query value]` | Protocol: create/update/delete |
| `->wire` | `[x]` | Protocol: convert to serializable data |
| `transact!` | `[src mutations]` | Protocol: atomic batch mutations |
| `snapshot` | `[src]` | Protocol: get immutable state snapshot |

### atom-source options

```clojure
{:id-key  :id       ; primary key field (default :id)
 :initial [...]}    ; initial data as a vector or an {id item} map
```

## Development

Run from the repository root:

```bash
bb rct collection     # Run RCT tests only
bb test collection    # Run the full Kaocha suite (RCT and integration)
bb dev collection     # Start REPL
bb cljr-test collection   # Run the RCT suite on ClojureCLR (needs cljr)
```
