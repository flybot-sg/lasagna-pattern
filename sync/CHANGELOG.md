# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- First release. Keeps the result of a pattern up to date somewhere else as the data changes, without writing your data: every server operation returns messages for you to send - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `:view` subscriptions: the server re-runs only the subscriptions a change can affect (`notify` with `:changes`, read-sets worked out from the pattern) and pushes view deltas; `editscript` deltas are optional - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `:replica` subscriptions: the client holds a replica of what its pattern reads, runs it locally and edits offline. Pushes are cut down to what each subscriber's own tree shows, and your accept function persists changes. Writes are checked as strictly as reads: a client can change only what its tree shows, and malformed or far-future deltas are refused. The default replica is last-writer-wins per attribute with `:counter` and `:set` merge types and collections stored by id - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- Patterns from clients are sandboxed, as in `remote`; named predicates registered with `:resolve` work in both modes - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- Reconnecting resumes from the client's version with `:history`, and drops what the subscriber's current tree no longer shows. `resync-where` sends fresh snapshots after a role change - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `sync.server` and `sync.connection`: the `Server` and `Connection` protocols, made by `start` and `connect`, each holding its own state. The connection is an async client with single callbacks, listeners, and offline support through a `Store` (memory, file, `localStorage`). Malformed client messages are refused with `:bad-message` (`message-problem`) - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `sync.edn`: handlers for types EDN has no syntax for, e.g. `java.time` values, written as tagged elements - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).

### Fixed

- Byte arrays (`byte[]` on the JVM; `Int8Array`, `Uint8Array` and `Uint8ClampedArray` in JavaScript) are compared by their bytes, anywhere in a value, sets and records included (`same-value?`). Reading the same bytes again from a source, or receiving the same cell again with its bytes in another array, is no longer an edit in the last-writer-wins replica. A push of bytes is no longer held back from a subscriber whose tree shows them, and a write over bytes the tree shows is no longer refused. A `:view` subscription is not pushed the same bytes again, and a connection's listener is not called again for them. `digest` counts their bytes, not their identity, so a replica holding bytes resumes without a resync. Byte arrays as ids or lookup values, e.g. `{:file/hash <bytes>}`, still match by identity: use a string there - [#60](https://github.com/flybot-sg/lasagna-pattern/issues/60).
- A subscriber's tree that cannot be built, e.g. because its database failed, is unavailable, never empty. Subscribing or resuming then gets an `:unavailable` error rather than a snapshot that would wipe the client. A change is answered `:unavailable` rather than `:forbidden`, and a push the subscriber misses is replaced by an `:unavailable` error. On `:unavailable`, a connection keeps its replica and pending changes and sends them again with backoff (`:retry-ms`), getting a fresh snapshot once the tree builds. Connections say so with `:retry true` on subscribe; a `:replica` client that does not, e.g. an older one, is sent nothing instead of `:unavailable`, so that it keeps what it holds, and gets a snapshot at the first notify or commit after the tree builds again - [#51](https://github.com/flybot-sg/lasagna-pattern/issues/51).
- A registry `:source` that cannot be read, e.g. because its database failed, no longer makes `notify` or `commit` throw for every subscriber. Each path is read on its own: one that fails is left as it is in the canonical state and read again at the next `notify`, `commit`, subscribe or resync, or `read-unread` (`unread?` tells), and is dropped once no subscription reads it. Until then the subscriptions reading there get `:unavailable` snapshots and changes, and others go on; `sync.server` reads it again before a change of a subscription that reads there. The registry takes `:on-unavailable` to report a tree or source that cannot be read, by default a warning on stderr - [#52](https://github.com/flybot-sg/lasagna-pattern/issues/52).

