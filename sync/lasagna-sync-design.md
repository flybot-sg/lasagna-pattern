# Lasagna Sync: Design

Lasagna Sync keeps the result of a pattern up to date somewhere else as the underlying data changes. It is a library built on `pattern` and follows its design: data in, data out, no I/O of its own, and `.cljc` throughout for CLJ and CLJS. Unlike `pattern` and `collection`, sync does not target ClojureCLR.

Sync never changes the user's source data. Mutations and storage belong to the user, who tells sync when something changed. Sync comes with batteries included: each moving part is a protocol with a default implementation, and any of them can be replaced.

## 1. Principles

- **Pull is the base.** Re-running a pattern and comparing results is always correct. Read-sets, deltas and replicas are optimizations on top, and every client can fall back to a full snapshot.
- **Sync updates views, never sources.** The user owns mutations and storage. Sync is told about changes; it does not perform them.
- **Data in, data out.** Deltas, messages, read-sets and errors are EDN. Sync does no I/O, and transport and persistence plug in through protocols. Types EDN has no syntax for go through EDN's own extension point, tagged elements: `sync.edn` takes a registry of `{tag {:type :write :read}}` handlers, used by the stores, the transport and the resume digests, without touching the global printer.
- **Replaceable batteries.** Every moving part is a protocol with a default implementation. A default that needs an extra library lives in its own namespace and is an optional dependency, the same way `sg.flybot.lasagna.pattern.malli` enables Malli in `pattern`.
- **Authorization is structural.** Each subscriber's pattern runs against that subscriber's own data tree, exactly as a pull does.
- **Async on the client, with callbacks.** Every client operation is asynchronous and takes a callback. Callbacks need no dependencies and work the same on CLJ and CLJS, with any store or transport.

## 2. Core functions (pure)

```clojure
(sync/run pattern data opts)       ;=> {:result vars} or {:error e}
(sync/reads pattern)               ;=> read-set, e.g. #{[:posts {:post/id 1}]}
(sync/affected? read-set changes)  ;=> boolean
(sync/diff delta-impl old new)     ;=> delta
(sync/patch delta-impl old delta)  ;=> new
```

- **Read-set.** `reads` works out the read-set from the pattern alone, without running it or wrapping the user's data. Nested map patterns, including indexed lookups like `{{:post/id 1} ?p}`, extend a path; the path stops at the first part that isn't a map pattern (a variable, literal, predicate or sequence pattern), which depends on the whole subtree there. A pattern over a sequence therefore reads all of it. That is coarse but correct.
- **Changes.** The user describes a change as paths into their data tree, e.g. `[[:posts {:post/id 1}]]`. A change covers everything under its path, and a change above a read (e.g. `[[:posts]]`) affects it too. `?_` matches any one segment, so `[?_ :posts {:post/id 1}]` reaches the same collection under every role. Two lookup queries are treated as disjoint only when they disagree on a shared key (`{:id 1}` and `{:id 2}`); `{:id 1}` and `{:author "bob"}` may select the same entity. If no paths are given, every subscription is treated as affected, which is slower but still correct.
- **Plain data.** A result is converted to plain data before it is diffed: seqs, sequential values and seqable collection objects (such as a bound lasagna collection) become vectors, and anything else can go through a `:realize` option. `sync` depends only on `pattern`.

## 3. Protocols and defaults

| Protocol | Responsibility | Default |
|---|---|---|
| `ViewDelta` | `diff`, `patch` and `combine` on pattern results | Core: full replacement, which has no dependencies and is always correct. Optional: editscript, in `sg.flybot.lasagna.sync.editscript` |
| `Replica` | The entity model, merging, turning local edits into deltas, and the data that patterns run against | `sync.lww`: per-leaf last-writer-wins (LWW) with a hybrid logical clock (HLC), in `sync.hlc`, plus counters and sets declared by path |
| `History` | Recent pushes per subscription, so a reconnecting client catches up without a snapshot | `memory-history`: in memory, bounded by count |
| `Store` | Async persistence of a client's subscriptions: views, replica state and pending changes | `sync.store`: `memory-store`, `file-store` (CLJ, one EDN file), `local-storage-store` (CLJS) |
| Transport | Moving messages | None in `sync`. `remote` has `sg.flybot.lasagna.remote.sync`: per-client subscription ids and reconnecting clients on CLJ and CLJS, with pluggable transports (`remote.sync.ws`: Ring's WebSocket API on the server; `remote.sync.sse`: Server-Sent Events and POSTs), wire formats negotiated per connection (`remote.format`: transit+json by default, EDN, transit+msgpack, CBOR) and framings (chunks) |

**The entity model is up to the `Replica` implementation.** Sync core does not define an entity, an ID or an attribute; those belong to the `Replica` protocol, which keeps it flexible. Merging is delta-state, so it is idempotent, commutative and associative.

**The default, `sync.lww`.** Data splits into leaves, the non-map values found by walking nested maps, and each leaf holds a cell `{:value :hlc :actor}`; a removed leaf holds a tombstone. The higher `[hlc actor]` wins. Entity maps therefore merge attribute by attribute. Collections of entities are declared with their id key, `{:collections {[:posts] :post/id}}`: their entities are stored by id (`[:posts {:post/id 1} :title]`), and `as-data` presents each as an `EntityColl` that looks entities up by query and iterates over them in a configurable sort order (by id by default), so a pattern can read the collection whole or by key. Its `validate` refuses client changes stamped more than `:max-drift` (default 60 s) ahead of the server's clock. The state is `{:clock :cells :data}`: the cells as a trie keyed by path segment, and the plain data they make, kept up to date on every merge by rebuilding only the subtree under the topmost cell on each changed path.

Protocols (all methods pure, except `Store`, which is async):

```clojure
(defprotocol Replica
  (empty-state [r])                     ;; initial replica state
  (merge-delta [r state delta])         ;; => state'
  (local-delta [r state after]          ;; the user edited `(as-data r state)` into `after` => delta
               [r state after paths])   ;; ... and `after` differs only at `paths` (a hint; may be ignored)
  (as-data     [r state])               ;; the data the pattern runs against
  (delta-paths [r delta])               ;; paths in `as-data` that the delta touches; empty when nothing changes
  (slice       [r state paths])         ;; the part of `state` overlapping `paths`, as a delta
  (restrict    [r delta shown seen])    ;; keep only what the subscriber's tree shows -> [delta seen]
  (validate    [r delta]))              ;; check a client's delta -> {:actor a} or {:error e}

(defprotocol History
  (record [h push])                     ;; => h', after recording a :push message
  (since  [h version]))                 ;; the pushes after `version` as an unbroken chain, or nil

(defprotocol Store                      ;; every operation calls cb once with {:result} or {:error}
  (load-item   [s k cb])
  (save-item   [s k v cb])
  (remove-item [s k cb])
  (item-keys   [s cb]))
```

**Data for patterns is kept ready.** The default replica keeps its data materialised and updates it on every merge, so `as-data` costs nothing and a pattern reads only the entities it touches. (An earlier plan to make it lazy with fun-map was dropped: there is nothing left to save.)

**Merge types.** Leaves are last-writer-wins unless declared with `:types` by path, with `?_` for any one segment: `{[:posts ?_ :likes] :counter, [:posts ?_ :tags] :set}`. A `:counter` keeps each actor's increment and decrement totals and merges them by maximum, so concurrent increments all count. A `:set` is an observed-remove set: each add carries a unique tag and a remove removes only the tags it has seen, so a concurrent add wins. Deleting the attribute itself is last-writer-wins against both. Text editing needs a sequence CRDT and is left to a replacement `Replica`.

**Projection goes through the subscriber's own tree.** For a replica delta, the server calls `restrict` with the subscriber's own tree. The default keeps a cell only where that tree shows an equal value (after `:realize`), and a tombstone only where the path is absent and the subscriber was sent the entity, so a field a role redacts is never sent in raw form. Whatever the subscriber's tree hides, including what collection decorators hide, never reaches that subscriber. The `Replica` implementation needs no separate notion of visibility.

**History is separate from merging.** `Replica` only knows how to merge state. Keeping recent pushes and serving catch-up is the job of `History`, so it can be replaced on its own, for example by a persistent log. It works the same for both modes, since it stores push messages: a chain of `:base`/`:version` pairs that a snapshot breaks.

**editscript as the view delta** (`juji/editscript`, CLJ and CLJS):

- An edit script is a plain vector of `[path op value]`. The ops are `:+`, `:-` and `:r`, plus `:s`, `:sw` and `:sl` for string diffs. `:-` is an explicit removal, so it can't be confused with a `nil` value.
- Paths into sequences are positional, and `:a-star` keeps scripts minimal by editscript's size measure. Inserting an element is usually a single `:+`, but for tiny elements editing in place can be smaller, e.g. `[{:id 1} {:id 3}]` to `[{:id 1} {:id 2} {:id 3}]` becomes a replace plus an add.
- `combine` merges several scripts into one, which lets a reconnecting client receive one script for all the changes it missed.
- Vector diffs are O(n²). When `:vec-timeout` runs out, editscript falls back to a replacement. For server fan-out, use `:quick` or a low timeout.

**Local changes without a mutation language.** On a replica client, the user changes the local data however they like. Sync diffs the entity before and after the change and turns the edits into `Replica` operations, so sync never needs a write syntax of its own.

## 4. Modes and messages

**Modes.** A subscription is either `:view` or `:replica`.

- `:view` (thin client): the server keeps the last view it sent each subscriber and pushes `ViewDelta`s.
- `:replica`: the server pushes `Replica` deltas projected through the subscriber's tree, and the client runs the pattern locally to derive its view.

**Scope.** A `:replica` subscription names the part of its role tree it works in, e.g. `{:scope [:member] :pattern '{:posts ?p}}`. Its pattern, read-set and replica paths are relative to the scope, so every role shares one canonical layout: that of the registry's `:source`, a data tree without role restrictions. The server keeps one canonical replica state and cuts each push down to what the subscriber's scoped tree shows.

**Messages** are data:

| Message | Shape |
|---|---|
| Subscribe | `{:type :subscribe :sub id :pattern p :mode m? :scope s? :version v?}`; `:version` when reconnecting |
| Resumed | `{:type :resumed :sub id :version v}`, after the pushes a reconnecting client missed, instead of a snapshot |
| Unsubscribe, resync | `{:type :unsubscribe :sub id}`, `{:type :resync :sub id}` |
| Snapshot | `{:type :snapshot :sub id :version v :result r}`, or `{... :mode :replica :delta d}` with the canonical state under the read-set |
| Push | `{:type :push :sub id :base v0 :version v1 :delta d :origin change-id?}` |
| Error | `{:type :error :sub id :error e}`. The last result is kept, and the error is sent again only if it changes |
| Change (replica mode) | `{:type :change :sub id :change-id cid :delta d}` |
| Ack or reject | `{:type :ack :sub id :change-id cid}` or `{:type :reject :sub id :change-id cid :error e}` |

**Versions.** A view delta applies only to the exact base it was computed from. If the client's version doesn't match `:base`, the client asks for a snapshot. An unknown or expired version always gets a snapshot.

## 5. Server

1. **Registry.** The registry of subscriptions (pattern, mode, read-set, last result, version) is a plain value. `notify` is pure and synchronous: it takes the registry and the user's changes and returns the updated registry plus the messages to send. Sending them is the caller's job.
2. **Fan-out.** For each affected subscription, either re-run the pattern and diff the result (`:view`) or project the replica delta through the subscriber's tree (`:replica`).
3. **Source changes.** For `:replica` subscriptions, `notify` re-reads the `:source` under the affected read-sets, turns the differences into a server delta (entities appearing become cells, entities leaving become tombstones), merges it into the canonical state and pushes it. Constrained patterns (`:when`, filters) run on the client, so entities entering or leaving them need nothing extra.
4. **Changes from replica clients.** `propose` merges an incoming change into a copy of the canonical state and returns a proposal with the paths it actually alters and the canonical data before and after. Writes are authorized as strictly as reads: the `Replica`'s `validate` refuses malformed deltas (cell shapes, variable segments, cells at or above a collection, entities addressed by anything but their id, another actor's counter or set entries, clocks too far ahead), and `propose` refuses with `:forbidden` any path not at or below the read-set (a query read covers an existing entity only if it matched before the change), or whose current value in the unrestricted `:source` the subscriber's tree does not show exactly (both read at the same moment, so a change not yet committed does not count as a difference). That is the rule for reads applied to writes: a client can only replace what it could have been sent. Deleting an entity the tree shows is the exception: it passes even when the role hides some of the entity's fields, since it reveals and writes nothing hidden. lww deletes an entity with one tombstone on it, which removes every older cell below it, and the proposal lists it in `:removed` so the accept function deletes through the subscriber's collection. Where the path is new, the entity or collection it goes in must be shown, and what may be created is for the accept function. The proposal carries the subscriber's `:tree`, so the accept function persists through the subscriber's own collections (e.g. `wrap-mutable` ones), and the delta's `:actor`, unverified. The user's accept function persists the proposal with their own mutations and answers through the single callback; `commit` then merges the delta into the current state (merging is commutative, so changes committed meanwhile are kept), re-reads the source at those paths to pick up anything storage changed, pushes, and acks; `reject` sends a `:reject`. A change that lost to a later one alters nothing and is acked without calling the accept function. `sync.server` wraps this: it holds the registry, calls the accept function and sends the messages. Cross-entity invariants such as uniqueness are checked in the accept function. Accept functions can run concurrently, each with a proposal from the state before the others commit, so a `:counter` is persisted as the difference between `:before` and `:after`, never as `:after`.
5. **Permission changes.** `:view` subscriptions follow on the next `notify`, which re-runs the pattern against the new tree. Pushes to `:replica` subscriptions only ever add what a tree shows, so data a client holds would stay after its access is revoked. When a session's role changes, call `resync-where` (or `sync.server/resync!`) for its subscriptions, with the new tree unless `:data` is a function: the snapshot replaces the client's replica state, which drops what it may no longer see.
6. **Reconnecting.** With a registry `:history`, each subscription records its pushes. A client subscribing again with the same pattern, mode and scope and the `:version` it holds gets the pushes it missed and `:resumed`; when the history does not reach back, it gets a snapshot. A resume must leave the client where a snapshot would: the missed pushes were cut down to the tree of the time, and the new tree may show less. For `:replica`, `:resumed` carries a `digest` (deterministic on CLJ and CLJS) of a fresh snapshot's data under the new tree; a client whose confirmed data differs marks itself stale and asks for a resync, so revoked data is dropped with no bookkeeping on the server. A `:view` subscription re-runs its pattern against the new tree and pushes the difference before `:resumed`. `detach` marks a subscription whose connection closed, which keeps running and recording, and `expire` removes those detached longer than a time-to-live. `sync.server` has `detach!` and `expire!`.

7. **What subscribers learn of hidden data.** A value cell reaches a subscriber only where its tree shows an equal value (after `:realize`). A removal inside a declared collection reaches it only for an entity it was sent: `restrict` keeps, per subscription, the set of entities it let through, so deleting a hidden entity sends nothing. Attribute names of a visible entity are treated as schema.

## 6. Client (`.cljc`, async)

- **Callbacks.** Every operation is asynchronous and takes a single callback as its last argument: subscribe, unsubscribe, local change, resync, and load and save through `Store`. The callback receives one value, either the result or an error as data (`{:error {:type ... :message ...}}`), matching how `pattern` and `collection` return failures. An operation calls its callback exactly once. Subscription pushes reach the client through a listener callback registered when it subscribes. Adapters for core.async or promises can be added later as optional namespaces.
- **Confirmed state plus pending changes.** A replica client keeps the confirmed state, which server deltas merge into, separate from its pending changes keyed by change ID. Its data is the confirmed state with the pending changes merged on top, so a change shows at once. An `:ack` drops the pending entry (the push before it already carried the change); a `:reject` drops it too, which rolls the change back.
- **`sync.connection`.** The async client: `subscribe!` (`:view` or `:replica`), `change!` with a pure edit function, `unsubscribe!`, `resubscribe!` after a reconnect (which also resends pending changes), and `receive!` for server messages. Listeners get a new result whenever it changes; in `:replica` mode the result comes from running the pattern on the replica.
- **Offline.** With a `:store`, `sync.connection` saves each subscription's view and pending changes whenever they change, and removes them on unsubscribe. After a restart, `restore!` loads them and `listen!` attaches listeners, so the app works from the replica while offline; edits stay pending. `resubscribe!` sends each subscription's version, so the server can resume it, and resends pending changes. A pending change that lost to a later edit meanwhile is acked without effect.
- **Role scope.** A replica is a projection of the role's tree. Clear it on logout or a role change.

## 7. Rollout

1. Core `run`, `diff` and `patch`, the replacement `ViewDelta`, the optional editscript namespace, and `:view` mode with the registry and version checks. **Done:** `registry`, `subscribe`, `notify`, `resync`, `unsubscribe` on the server and a pure `client`/`receive` on the client.
2. Read-sets and `affected?`. **Done:** `reads`, `affected?`, and `notify` with `:changes`.
3. The `Replica` protocol with the LWW/HLC default, `:replica` mode, and the async client. **Done:** the `Replica` protocol, `sync.hlc`, the LWW default with declared collections in `sync.lww`, `:replica` subscriptions with scopes and a canonical source, `propose`/`commit`/`reject`, `sync.server`, and `sync.connection` for both modes.
4. `Store`, the offline outbox, `History`, permission changes, and more merge types (counter, OR-set, text). **Done:** `History` with `memory-history`, resuming, `detach`/`expire`; `Store` with memory, file and `localStorage` stores; offline support in `sync.connection`. Permission changes with `resync-where`, and `:counter` and `:set` merge types in `sync.lww`.
5. A transport. **Done:** WebSockets (`sg.flybot.lasagna.remote.sync.ws`) and Server-Sent Events (`sg.flybot.lasagna.remote.sync.sse`) in `remote`, with the wire format negotiated per connection. Both are tested over Jetty with the JVM client in every format, and with the CLJS client in node.

## 8. Open questions

- **Text.** Collaborative text editing needs a sequence CRDT; it belongs in a replacement `Replica` rather than the default.

## 9. Risks and limits

- LWW silently drops one of two concurrent edits to the same attribute. Declare a `:counter` or `:set` where that matters, or replace the `Replica` implementation.
- A `:set` keeps the tag of every add and remove, so it grows with its history.
- Deleting an entity loses to a concurrent edit stamped later, which brings back the entity with only that attribute. A `:counter` brought back this way keeps its count from before the delete, since its per-actor totals carry no timestamps. Dropping old counts at merge time would make replicas disagree, depending on whether the tombstone or the edit arrived first.
- Revoking access in `:replica` mode needs a `resync`; until then a client keeps what it already holds.
- A client with a skewed clock can win every conflict. The default replica uses an HLC and refuses client timestamps more than `:max-drift` ahead, by default.
- View deltas require an exact base. A mismatch costs a snapshot.
- Diffing large vectors is expensive. Tune `:algo` and `:vec-timeout`.
- A pattern that filters or scans a sequence has a coarse read-set, so it is re-run on any change to that sequence.
- Variable bindings (`?x`) are derived values. In `:replica` mode, sync the underlying entities.
- In `:replica` mode, a collection iterates in its sort order, not the source's order, and collections that are not declared are one leaf, so concurrent edits inside them conflict.
- The server keeps the canonical replica state in memory, covering everything any replica subscription has read.

**Costs** of the default replica, with C the number of canonical cells, R the size of the source data under the read paths being re-read, and D the size of a delta. Measured on the JVM with one changed post among 1k to 100k:

| Operation | Cost | 100k posts |
|---|---|---|
| `notify` for changed paths (`incorporate`) | O(R + D log C): reads the source only under the affected read-sets, and diffs only those paths, passed to `local-delta` as a hint | 0.05 ms |
| `propose` | O(D log C) | 0.02 ms |
| `merge-delta`, `as-data`, `slice` for one entity | O(D log C), O(collections), O(size of the slice) | under 0.01 ms |
| A client edit with a `:paths` hint | O(D log C) | under 0.1 ms |
| A client edit without a hint | O(keys of each map on the changed spine): one hash lookup per untouched key, since Clojure maps cannot be diffed structurally | 11 ms |
| A read of a whole collection | O(collection size), as for any pull of it | |
