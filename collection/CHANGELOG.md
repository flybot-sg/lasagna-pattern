# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Write keys: `lookup-key` runs a lookup key `[query value]` as `mutate!` on a `Mutable` collection, and returns a `:not-found` error on nil and a `:forbidden` error on any other. An update or a delete that matches no item is a `:not-found` error too. Any other key goes to `get`, which only reads. `write-key?` tells a write key, and `write-op` names its write - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `lookup-key-schema` in `collection.malli`: a Malli schema of the keys of a pattern, from a map with a schema per operation, `:read`, `:create`, `:update` and `:delete`. It checks each key before a write runs. It is a `:multi` with a branch per operation - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `wire-form` in `collection.malli`: a Malli schema as data a client can compile, on CLJ and CLJS. The namespace also makes Malli schemas `Wireable` on CLJ, which `sg.flybot.pullable.malli` did: require it to serve a Malli schema - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `error` and `error?`: the error value a wrapper returns to refuse a read or a write - [#72](https://github.com/flybot-sg/lasagna-pattern/issues/72).
- `realize`: converts each `Wireable` in a value with `->wire`, then each one in what `->wire` returns, until only Clojure data remains - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

### Changed

- `validated` takes the map of `lookup-key-schema`: `:create` with the schema of the value, `:update` with the pair `[query value]`, and `:delete` with the schema of the query. `:query` is gone. It allows only the writes the map names. Before, an omitted schema allowed any value, so an update policy also allowed deletes. Any other write returns `:invalid-mutation` with `["not allowed"]`, and the message of a refused write is the humanized `[query value]` pair - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `wrap-mutable` refuses a `mutate!` with a nil query and a nil value before its function runs, as a collection does - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `validated` returns `(error :invalid-mutation message)`, not `{:error {:type :invalid-mutation :message message}}` - [#72](https://github.com/flybot-sg/lasagna-pattern/issues/72).
- `->wire` of `read-only` and `wrap-mutable` returns the wrapped value: call `realize` for Clojure data. Over plain data, such as `(read-only {:a 1})`, `->wire` threw - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `get` with a key that is not a map throws "A query is a map". It returned nil, so a mistyped query or write looked like a missing item - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- The exception of a query a collection cannot answer, such as "No index for query", holds an `:invalid-query` `error` in its `ex-data` - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

## [0.1.5] - 2026-09-25

### Added

- Runs on [ClojureCLR](https://github.com/clojure/clojure-clr); the wrappers implement `ILookup`, `Seqable` and `Counted` there too, and `bb cljr-test collection` runs the RCT suite. `validated` and `sample` stay JVM/JS only (Malli) - [#34](https://github.com/flybot-sg/lasagna-pattern/issues/34).

## [0.1.4] - 2026-09-17

### Changed

- `validated` moved to `sg.flybot.pullable.collection.malli` and `metosin/malli` is no longer a dependency. Add it to your deps to use `validated` or `sample` - [#31](https://github.com/flybot-sg/lasagna-pattern/issues/31).
- `sg.flybot.pullable.collection.malli` marked `^:no-doc`, hidden from the cljdoc API listing - [#31](https://github.com/flybot-sg/lasagna-pattern/issues/31).

## [0.1.3] - 2026-09-03

### Fixed

- `read-only` and `wrap-mutable` implement `Seqable` and `Counted` only when the wrapped collection implements them. Wrapping a lookup-only collection (`lookup`, or any ILookup-only type) no longer sets `seqable?` to true and then throws on `seq` - [#18](https://github.com/flybot-sg/lasagna-pattern/issues/18).

## [0.1.2] - 2026-09-03

### Added

- `validated` wrapper: Malli validation of mutation input against `:query`, `:create` and `:update` schemas. Invalid input returns `{:error {:type :invalid-mutation :message <humanized>}}` without touching the inner collection

## [0.1.0] - 2026-02-19

### Added

- `DataSource` protocol for pluggable storage backends
- `Mutable` protocol for unified CRUD mutations
- `Wireable` protocol for Transit/EDN serialization
- `collection` constructor wrapping DataSource in ILookup + Seqable + Mutable
- `read-only` wrapper to disable mutations
- `wrap-mutable` for custom mutation logic with read delegation
- `lookup` for non-enumerable keyword-value resources
- `atom-source` in-memory DataSource with `TxSource` support
- Index-based query validation
