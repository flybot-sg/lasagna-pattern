# Lasagna Sync: Design

Lasagna Sync keeps the result of a pattern up to date somewhere else as the underlying data changes. It is a library built on `pattern` and follows its design: data in, data out, no I/O of its own, and `.cljc` throughout for CLJ and CLJS. Unlike `pattern` and `collection`, sync does not target ClojureCLR.

Sync never changes the user's source data. Mutations and storage belong to the user, who tells sync when something changed. Sync comes with batteries included: each moving part is a protocol with a default implementation, and any of them can be replaced.

## 1. Principles

- **Pull is the base.** Re-running a pattern and comparing results is always correct. Read-sets, deltas and replicas are optimizations on top, and every client can fall back to a full snapshot.
- **Sync updates views, never sources.** The user owns mutations and storage. Sync is told about changes; it does not perform them.
- **Data in, data out.** Deltas, messages, read-sets and errors are EDN. Sync does no I/O, and transport and persistence plug in through protocols.
- **Replaceable batteries.** Every moving part is a protocol with a default implementation. A default that needs an extra library lives in its own namespace and is an optional dependency, the same way `sg.flybot.pullable.malli` enables Malli in `pattern`.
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
- **Plain data.** A result is converted to plain data before it is diffed: lazy seqs become vectors, and values that aren't plain data go through a `:realize` option (for example `collection`'s `->wire`). `sync` depends only on `pattern`.

## 3. Protocols and defaults

| Protocol | Responsibility | Default |
|---|---|---|
| `ViewDelta` | `diff`, `patch` and `combine` on pattern results | Core: full replacement, which has no dependencies and is always correct. Optional: editscript, in `sg.flybot.pullable.sync.editscript` |
| `Replica` | The entity model, merging, turning local edits into deltas, and the data that patterns run against | Per-attribute last-writer-wins (LWW) with a hybrid logical clock (HLC). Optional: lazy data through fun-map, in `sg.flybot.pullable.sync.fun-map` |
| `History` | Deltas by version, catch-up for reconnecting clients, retention | In-memory, bounded |
| `Store` | Async persistence of the replica state and the outbox on the client | In-memory |
| Transport | Moving messages | None in `sync`. A WebSocket or SSE adapter belongs in `remote`, which already owns HTTP and Ring |

**The entity model is up to the `Replica` implementation.** Sync core does not define an entity, an ID or an attribute; those belong to the `Replica` protocol, which keeps it flexible. The default implementation treats an entity as a map with an ID key, holds one cell `{value, hlc, actor}` per attribute, and writes a tombstone cell for a delete. Merging is delta-state, so it is idempotent, commutative and associative.

Draft protocols (all methods pure; method names not final):

```clojure
(defprotocol Replica
  (empty-state [r])                     ;; initial replica state
  (merge-delta [r state delta])         ;; => state'
  (local-delta [r state after])         ;; the user edited `(as-data r state)` into `after` => delta
  (as-data     [r state])               ;; map the pattern runs against; plain, or lazy with fun-map
  (delta-paths [r delta])               ;; paths in `as-data` that the delta touches
  (restrict    [r delta tree]))         ;; keep only the parts the subscriber's own tree shows

(defprotocol History
  (record [h version delta])            ;; => h'
  (since  [h version])                  ;; combined catch-up delta, or nil to force a snapshot
  (trim   [h version]))                 ;; drop history older than `version`
```

**Data for patterns can be a lazy map.** `as-data` returns a map that patterns treat as plain data. By default it is an ordinary, fully computed map. With the optional `fun-map` dependency, `sg.flybot.pullable.sync.fun-map` makes it lazy: parts of the map are computed only when read, so a pattern reads only the entities it touches without building the whole data tree first.

**Projection goes through the subscriber's own tree.** For a replica delta, the server calls `restrict` with the subscriber's own tree, which keeps only the paths that tree shows. Whatever the subscriber's tree hides, including what collection decorators hide, never reaches that subscriber. The `Replica` implementation needs no separate notion of visibility.

**History is separate from merging.** `Replica` only knows how to merge state. Keeping deltas by version and serving catch-up is the job of `History`, so it can be replaced on its own, for example by a persistent log.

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

**Messages** are data:

| Message | Shape |
|---|---|
| Subscribe | `{:pattern p :mode m :version v?}` |
| Snapshot | `{:type :snapshot :sub id :version v :result r}`, or a replica state in `:replica` mode |
| Push | `{:type :push :sub id :base v0 :version v1 :delta d :origin change-id?}` |
| Error | `{:type :error :sub id :error e}`. The last result is kept, and the error is sent again only if it changes |
| Change (replica mode) | `{:change-id id :delta d}` |
| Ack or reject | `{:change-id id :result r}` or `{:change-id id :error e}` |

**Versions.** A view delta applies only to the exact base it was computed from. If the client's version doesn't match `:base`, the client asks for a snapshot. An unknown or expired version always gets a snapshot.

## 5. Server

1. **Registry.** The registry of subscriptions (pattern, mode, read-set, last result, version) is a plain value. `notify` is pure and synchronous: it takes the registry and the user's changes and returns the updated registry plus the messages to send. Sending them is the caller's job.
2. **Fan-out.** For each affected subscription, either re-run the pattern and diff the result (`:view`) or project the replica delta through the subscriber's tree (`:replica`).
3. **Membership.** A change can make a constrained pattern (`:when`, filters) gain or lose entities. In `:replica` mode the server sends the full entity state when one enters and an explicit leave signal when one exits.
4. **Changes from replica clients.** The server merges an incoming change and passes the result to a user-supplied function, which accepts or rejects it and writes it to the user's storage. It is the only async part of the server API, because storage writes usually are, and it uses the same single callback as the client. The user then calls `notify` as for any other change. Cross-entity invariants such as uniqueness are checked in that function.
5. **Permission changes.** If a subscriber's tree stops exposing a path, the server pushes a forbidden error as data for that branch. A role change closes the subscription, and the client resubscribes.
6. **Retention.** The server keeps recent deltas in `History`. When `since` returns nil for an older version, the server sends a snapshot.

## 6. Client (`.cljc`, async)

- **Callbacks.** Every operation is asynchronous and takes a single callback as its last argument: subscribe, unsubscribe, local change, resync, and load and save through `Store`. The callback receives one value, either the result or an error as data (`{:error {:type ... :message ...}}`), matching how `pattern` and `collection` return failures. An operation calls its callback exactly once. Subscription pushes reach the client through a listener callback registered when it subscribes. Adapters for core.async or promises can be added later as optional namespaces.
- **Confirmed view plus overlay.** The client keeps the confirmed view, which server deltas patch, separate from an optimistic overlay keyed by change ID. After each patch the overlay is applied again, so positional deltas never land on optimistic data.
- **Echoes.** A push whose `:origin` matches a pending change ID removes that overlay entry. A reject rolls the entry back.
- **Offline.** A replica client persists its state and outbox through `Store`, and replays the outbox when it reconnects.
- **Role scope.** A replica is a projection of the role's tree. Clear it on logout or a role change.

## 7. Rollout

1. Core `run`, `diff` and `patch`, the replacement `ViewDelta`, the optional editscript namespace, and `:view` mode with the registry and version checks. **Done:** `registry`, `subscribe`, `notify`, `resync`, `unsubscribe` on the server and a pure `client`/`receive` on the client.
2. Read-sets and `affected?`. **Done:** `reads`, `affected?`, and `notify` with `:changes`.
3. The `Replica` protocol with the LWW/HLC default, `:replica` mode, and the async client. **Done:** the `Replica` protocol, `sync.hlc`, the LWW default in `sync.lww`, `handle` for client messages, and the callback client for `:view` mode in `sync.connection`. **Open:** `:replica` mode on the server and client.
4. `Store`, the offline outbox, and more merge types (counter, OR-set, text).

## 8. Open questions

- **The final `Replica` and `History` method sets.** The drafts in section 3 are a starting point.
## 9. Risks and limits

- LWW silently drops one of two concurrent edits to the same attribute. Use another merge type where that matters, or replace the `Replica` implementation.
- A client with a skewed clock can win every conflict. The default replica uses an HLC and clamps timestamps that are far in the future.
- View deltas require an exact base. A mismatch costs a snapshot.
- Diffing large vectors is expensive. Tune `:algo` and `:vec-timeout`.
- A pattern that filters or scans a sequence has a coarse read-set, so it is re-run on any change to that sequence.
- Variable bindings (`?x`) are derived values. In `:replica` mode, sync the underlying entities.
