# sync

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

Keeps the result of a pattern up to date somewhere else as the underlying data changes: subscriptions, deltas, and optional offline-capable replicas, built on `pattern`.

- **Pull is the base.** Re-running a pattern is always correct; deltas, read-sets and replicas only make it cheaper.
- **Sync never writes your data.** You own mutations and storage and tell sync what changed. Changes from replica clients go through an accept function you write.
- **Data in, data out.** Messages, deltas and errors are EDN. Sync does no I/O: you move the messages.
- **Batteries included, all replaceable.** Every moving part is a protocol with a default.
- **Authorization stays structural.** Each subscriber's pattern runs against its own data tree, as a pull does.

CLJ and CLJS. Not ClojureCLR. **Status:** unreleased. The design and its rationale are in [lasagna-sync-design.md](./lasagna-sync-design.md).

## Installation

Not yet published. The planned coordinates:

```clojure
{:deps {sg.flybot/lasagna-sync {:mvn/version "RELEASE"}}}
```

The only required dependency is `sg.flybot/lasagna-pattern`. Optional:

| Dependency | Require | Enables |
|---|---|---|
| `juji/editscript` | `sg.flybot.pullable.sync.editscript` | Edit-script view deltas instead of sending the whole new result |

## Two modes

| | `:view` | `:replica` |
|---|---|---|
| Who runs the pattern | The server | The client, against its replica |
| What is sent | Results, then view deltas | Entity state, then replica deltas |
| Client writes | Your usual mutation path (e.g. `remote`) | `change!`: optimistic, merged, accepted by you |
| Offline | Shows the last result | Reads and edits; edits sent on reconnect |

## `:view` mode

The server keeps a registry, a plain value. Every operation returns `[registry messages]`; sending the messages is your job.

```clojure
(require '[sg.flybot.pullable.sync :as sync])

(def db (atom {:posts [{:id 1 :title "Hello"}]}))

;; server: subscribe returns a snapshot message
(def step1 (sync/subscribe (sync/registry) :s1 {:pattern '{:posts ?posts}
                                                :data    #(deref db)}))
(second step1)
;=> [{:type :snapshot :sub :s1 :version 1 :result {posts [{:id 1 :title "Hello"}]}}]

;; you change the data, then tell sync where
(swap! db update :posts conj {:id 2 :title "World"})
(def step2 (sync/notify (first step1) {:changes [[:posts]]}))
(second step2)
;=> [{:type :push :sub :s1 :base 1 :version 2 :delta {:replace {posts [...]}}}]

;; client: a pure value too
(def c (reduce sync/receive (sync/client) (concat (second step1) (second step2))))
(sync/view c :s1)
;=> {:version 2 :result {posts [{:id 1 :title "Hello"} {:id 2 :title "World"}]}}
```

`:data` is the subscriber's own tree, or a no-arg function returning it, called on every run, so a role tree can be rebuilt from the session.

### Telling sync what changed

`notify` re-runs only the subscriptions a change can affect. Sync works out each pattern's read-set from the pattern itself:

```clojure
(sync/reads '{:member {:posts {{:post/id 1} ?p}}})
;=> #{[:member :posts {:post/id 1}]}

(sync/affected? #{[:member :posts {:post/id 1}]} [['?_ :posts {:post/id 1} :title]]) ;=> true
(sync/affected? #{[:member :posts {:post/id 1}]} [['?_ :posts {:post/id 2}]])        ;=> false
```

- A change covers everything below its path.
- `?_` matches any one segment, e.g. any role.
- Without `:changes`, everything is re-run, which is slower but still correct.

### Smaller deltas

```clojure
(require '[sg.flybot.pullable.sync.editscript :as es])

(sync/registry {:delta (es/delta {:algo :quick})})
(sync/client   {:delta (es/delta)})
;; a push's :delta is then an edit vector, e.g. [[[posts 1] :+ {:id 2 ...}]]
```

## `:replica` mode

Clients hold a CRDT replica of the entities their pattern reads, run the pattern locally, and edit offline.

### Layout and scope

The registry keeps one canonical replica of a `:source` tree with no role restrictions. A replica subscription names the part of its role tree it works in, its `:scope`, and its pattern is relative to that scope:

```clojure
(require '[sg.flybot.pullable.sync.lww :as lww])

;; shared by the server and every client
(def layout {:collections {[:posts] :post/id}               ; entities stored by id
             :types       {'[:posts ?_ :likes] :counter     ; concurrent increments add up
                           '[:posts ?_ :tags]  :set}})      ; observed-remove set

(def role-tree  {:member {:posts member-posts}  :admin {:posts posts}})
(def source     {:posts posts})                             ; same layout, no restrictions
```

Each subscriber receives only what its own tree shows. A cell is sent only where that tree shows an equal value, so a field a role hides or redacts is never sent.

### Server

`sync.server` holds the registry, runs your accept function, and sends messages. `start` returns a `Server`, which keeps the registry to itself: read it with `server/registry`, change it only through the functions below.

```clojure
(require '[sg.flybot.pullable.sync.server :as server])

(def srv
  (server/start
   {:registry (sync/registry {:replica (lww/replica (assoc layout :actor "server"))
                              :source  source
                              :history (sync/memory-history)})  ; resume on reconnect
    :send     (fn [msg] (send-to-client! (:sub msg) msg))
    :accept   (fn [{:keys [tree paths removed after]} cb]
                ;; persist through the subscriber's own tree, so that its
                ;; collections apply your usual authorization to the write
                (let [removed (set removed)]
                  (doseq [[coll q attr :as path] paths]
                    (if (and (nil? attr) (removed path))
                      (delete-from-collection! (get tree coll) q)  ; the entity was deleted
                      (update-in-collection! (get tree coll) q attr (sync/get-path after path nil)))))
                (cb {:result :ok}))}))                    ; or (cb {:error {:type ...}})

;; for every message from a client
(server/receive! srv msg {:data (role-tree-for session)})

;; after you change data outside sync
(server/notify! srv {:changes [['?_ :posts {:post/id 1}]]})
```

A proposal carries `:paths` (the canonical paths the change actually alters), `:removed` (those it removes; a path ending in a query such as `[:posts {:post/id 1}]` deletes that entity), `:before`/`:after` (the canonical data), `:tree`, the subscriber's own data tree under its scope, and `:actor`, the replica actor the delta names. `:actor` is unverified, since any client can claim any actor, so tie it to the session if it matters. Accept functions can run at the same time, each with a proposal made from the state before the others were committed. So for a `:counter`, store the difference rather than the value in `:after`, or concurrent increments overwrite each other:

```clojure
(swap! db update-in [id :likes] + (- (sync/get-path after path 0) (sync/get-path before path 0)))
```

Some changes are settled before your accept function sees them:

- **`:invalid-delta`**, from the replica's `validate`: malformed cells, a map as a cell's value (cells hold leaves), `?_` segments, a cell at or above a collection, an entity addressed by anything but its `{id-key v}`, mixed actors, or another actor's `:counter` or `:set` entries. lww also refuses changes stamped more than `:max-drift` ms ahead (`:clock-drift`, default 60 s).
- **`:forbidden`**: a path not at or below the subscription's read-set, or one whose current value the subscriber's tree does not show exactly as it is. Writes follow the same rule as reads, so a client can only replace what it was sent: not a field its role hides or redacts, nothing of an entity it cannot see, not a collection its tree filters. A new entity, or a new attribute of an entity the tree shows, passes, so decide about those in the accept function, e.g. by writing through `:tree` with `wrap-mutable` collections. So does deleting an entity the tree shows, even when its role hides some of its fields: a delete reveals and writes nothing hidden, and whether this subscriber may delete it is again for the accept function.
- A change that lost to a later edit alters nothing, so it is acked without calling you.

Removals inside a declared collection are sent only to subscribers who were sent the entity, so a subscriber never learns the id of a hidden entity. Declare `:collections` wherever entities may be hidden: outside them, a removal is sent wherever the subscriber's tree shows nothing. Attribute names of entities it can see count as schema, not data.

The pure functions underneath are `sync/propose`, `sync/commit` and `sync/reject`.

### Client

`sync.connection` wraps the pure client in an async API: `connect` returns a `Connection`, which keeps the client state to itself. Every operation takes a single callback, called once with `{:result ...}` or `{:error ...}`. A listener is called each time the result changes.

```clojure
(require '[sg.flybot.pullable.sync.connection :as conn])

(def c (conn/connect {:send    #(ws-send! socket %)
                      :replica (lww/replica (assoc layout :actor client-id))}))
;; your transport: (conn/receive! c msg) for every server message
;; or, over WebSockets with remote: (remote-sync/connect (ws/transport url) {:replica ...})

(conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
                 render!                          ; listener
                 (fn [{:keys [result error]}]))   ; first result, once

;; edit the data however you like; it shows at once and stays pending
(conn/change! c :mine #(update-in % [:posts {:post/id 1} :likes] inc)
              (fn [{:keys [result error]}]))     ; acked, or rejected and rolled back
```

In replica data, a declared collection reads like a lasagna collection: `(get posts {:post/id 1})`, `(seq posts)`. You edit it with `assoc-in`, `conj` to add an entity, and `(assoc posts query nil)` to remove one.

### Offline and reconnecting

A reconnecting client resumes from the version it holds: the server sends just the pushes it missed. Those pushes were cut down to the subscriber's tree when they were made, and the tree may have changed since, e.g. the role. So `:resumed` carries a digest of what a fresh snapshot would hold now. A client whose data differs asks for a resync, and the snapshot drops what it may no longer see. A `:view` subscription re-runs its pattern against the new tree when it resumes.


```clojure
(require '[sg.flybot.pullable.sync.store :as store])

(def c (conn/connect {:send ... :replica ... :store (store/local-storage-store)}))

;; at start-up, online or not
(conn/restore! c (fn [_]
                   (conn/listen! c :mine render!)))   ; works from the saved replica

;; whenever the connection (re)opens
(conn/resubscribe! c (fn [_]))   ; resumes from its version, resends pending edits
```

On the server, keep a dropped connection's subscriptions resumable for a while:

```clojure
(server/detach! srv sub-ids)   ; when a connection closes
(server/expire! srv 60000)     ; periodically: drop those detached over a minute ago
```

Stores: `memory-store`, `file-store` (CLJ, one EDN file), `local-storage-store` (CLJS).

### Predicates

Patterns from clients are sandboxed: `:when` may only use a whitelist of type checks such as `string?`. For anything more, e.g. matching a regex, the server names a predicate and clients refer to it by name. In `:replica` mode the client runs the pattern, so give it the same names:

```clojure
(require '[sg.flybot.pullable.sandbox :as sandbox])

(def resolve (sandbox/resolver (assoc sandbox/safe-predicates
                                      'slug? #(boolean (re-matches #"[a-z0-9-]+" %)))))

(sync/registry {:resolve resolve ...})   ; server
(conn/connect  {:resolve resolve ...})   ; client, or remote-sync/connect

;; '{:posts {{:post/id 1} {:slug (?s :when slug?)}}}
```

A client without the name gets `:invalid-pattern`. Regexes themselves are not sent in patterns: EDN has no syntax for them, and a client's regex would run on the server in `:view` mode.

### Types EDN has no syntax for

Messages and stores are EDN. For other types, e.g. `java.time` values, use EDN's extension point, the tagged element `#tag form`. Name a write and read pair per tag, for each platform:

```clojure
;; CLJ
(def handlers
  {'time/date {:type java.time.LocalDate :write str :read #(java.time.LocalDate/parse %)}})

;; CLJS: the same tag, any type you like on this side
(def handlers
  {'time/date {:type goog.date.Date :write #(.toIsoString % true) :read #(goog.date.Date.fromIsoString %)}})

(sync.edn/write {:on (java.time.LocalDate/of 2026 12 3)} {:handlers handlers})
;=> "{:on #time/date \"2026-12-03\"}"
```

Pass the same handlers wherever sync data is written or compared:

- the wire format: `remote-sync/start` and `remote-sync/connect`, for their default formats (transit, EDN or CBOR take the same handlers; see [remote's wire formats](../remote#wire-formats));
- the stores: `(store/file-store path {:handlers handlers})`, `(store/local-storage-store prefix {:handlers handlers})`;
- `sync/registry` and `sync/client` (or `conn/connect`): resume digests compare values by their tagged form, so a `LocalDate` and its `goog.date.Date` count as equal.

A type matches its handler exactly, not through subclasses. Writing a value that is neither EDN nor handled throws where it is written: a client's `change!` fails with `{:error {:type :send}}` and is rolled back, and a server message becomes an `:encode` error for that subscription.

### Permission changes

Replica pushes only ever add what a tree shows. Reconnecting takes care of a role that changed in the meantime (see above). For a client that stays connected, send its subscriptions fresh snapshots; the client replaces its replica with the snapshot:

```clojure
(server/resync! srv (set (sub-ids-of session)) {:data (role-tree-for session)})
```

## Replacing the batteries

| Protocol | Default | Replace it to |
|---|---|---|
| `ViewDelta` | `replace-delta`; `editscript/delta` | Use another diff format |
| `Replica` | `lww/replica` | Use another CRDT, e.g. for collaborative text |
| `History` | `memory-history` | Keep catch-up history in a persistent log |
| `Store` | `memory-store`, `file-store`, `local-storage-store` | Store replicas in IndexedDB, SQLite, ... |

Transport is yours: anything that delivers the messages both ways. [`remote`](../remote#sync-over-websockets-or-server-sent-events-optional) has `sg.flybot.pullable.remote.sync`, a server and a reconnecting `connect` for CLJ and CLJS clients. Its transports (WebSocket and Server-Sent Events provided), wire formats (transit+json by default, EDN, transit+msgpack, CBOR) and framings (chunks) all plug in, and the format is negotiated for each connection.

## Limits

- Concurrent edits to the same last-writer-wins attribute keep one of them. Declare a `:counter` or `:set` where that matters.
- An edit made concurrently with deleting an entity, but stamped later, brings the entity back with only that attribute. A `:counter` brought back this way keeps its count from before the delete.
- In `:replica` mode, a collection iterates in its sort order (by id by default), not the source's order.
- The server keeps the canonical replica in memory.
- Text editing needs a sequence CRDT: use a replacement `Replica`.

Costs and the remaining limits are in the [design](./lasagna-sync-design.md#9-risks-and-limits).

## Development

```bash
bb test sync        # JVM: clojure.test suite and RCT (kaocha)
bb rct sync         # JVM: RCT only
bb cljs-test sync   # CLJS: clojure.test suite on node
```
