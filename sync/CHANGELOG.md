# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `connection/connect` takes `:resolve`, used when a `:replica` subscription's pattern runs on the client, so it can use the same named predicates as the registry.
- `sync.edn`: EDN with handlers, `{tag {:type :write :read}}`, for types EDN has no syntax for, written as tagged elements. The file and `localStorage` stores, `registry` and `client` (for resume digests) take `:handlers`. Writing an unhandled value throws.
- `connection/change!` rolls a change back when `:send` throws, with `{:error {:type :send}}`.
- `digest`: a hash of data, the same on CLJ and CLJS. Resuming checks it: `:resumed` for a `:replica` subscription carries the digest of a fresh snapshot under the subscriber's current tree, and a client whose data differs resyncs, dropping what it may no longer see. A resumed `:view` subscription re-runs against its new tree.
- A `clojure.test` suite that runs on the JVM (with the RCT blocks, under kaocha) and on ClojureScript under node: `bb cljs-test sync`.
- `run`: run a pattern and get its variable bindings as plain data, with errors as data.
- `ViewDelta` protocol with `diff`, `patch` and `combine`; `replace-delta` is the dependency-free default.
- `sg.flybot.pullable.sync.editscript`: edit-script view deltas, enabled by adding the optional `juji/editscript` dependency.
- Patterns are sandboxed by default with `sg.flybot.pullable.sandbox`, as in `remote`.
- `reads` and `affected?`: a pattern's read-set, worked out from the pattern alone, and whether changed paths can affect it. `notify` takes `:changes` and re-runs only the affected subscriptions.
- `Replica` protocol, with `sg.flybot.pullable.sync.lww/replica` as the default: last-writer-wins per leaf, ordered by a hybrid logical clock (`sg.flybot.pullable.sync.hlc`).
- `handle`: apply a client message (`:subscribe`, `:unsubscribe`, `:resync`) to the registry.
- `sg.flybot.pullable.sync.connection`: async client for `:view` subscriptions with single callbacks and listeners; resyncs automatically when a push does not apply.
- `:replica` subscriptions: a `:scope` in the subscriber's tree, a canonical `:source` and server `Replica` in the registry, and pushes cut down to what each subscriber's own tree shows. `propose`, `commit` and `reject` handle client changes around an async accept step; `sg.flybot.pullable.sync.server` runs it with your accept function. The pure client gains `change` and `replica-data`, and `sync.connection` gains `change!`.
- The LWW replica keeps its cells in a trie and its data materialised, so merges, local edits and `notify` cost what changed rather than the size of the state. `local-delta` takes an optional `paths` hint, used by `notify`, `sync/change` and `connection/change!`.
- `lww/replica` takes `:collections` (`{path id-key}`) and `:sort`: entities are stored by id and presented as an `EntityColl` that patterns read whole or by key. `lww/drift-check` refuses changes stamped too far ahead.
- `History` protocol with `memory-history`: with a registry `:history`, a client subscribing again with its `:version` gets the pushes it missed and `:resumed` instead of a snapshot. `detach` and `expire` keep a disconnected subscription resumable for a while; `sync.server` has `detach!` and `expire!`.
- `Store` protocol, with `memory-store`, `file-store` (CLJ) and `local-storage-store` (CLJS) in `sg.flybot.pullable.sync.store`. `sync.connection` takes a `:store` and saves views and pending changes; `restore!` and `listen!` bring them back after a restart, and `resubscribe!` sends versions and resends pending changes.
- `resync` takes a new `:data` tree, and `resync-where` resyncs every subscription matching a predicate, e.g. after a session's role changed; a replica client replaces its state with the snapshot. `sync.server/resync!` wraps it.
- `lww/replica` takes `:types`: `:counter` and `:set` (observed-remove) leaves, declared by path with `?_` for any segment.
- `:view` subscriptions: a pure server registry (`registry`, `subscribe`, `notify`, `resync`, `unsubscribe`) that returns messages to send, and a pure client (`client`, `receive`, `view`, `stale`) with version checks.
