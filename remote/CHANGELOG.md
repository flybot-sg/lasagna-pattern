# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `sg.flybot.pullable.remote.sync`: `lasagna-sync` between processes, with `lasagna-sync` on the classpath. The server (`start`) and the client (`connect`, CLJ and CLJS, reconnecting with backoff and resuming) know no transport or wire format: transports implement `remote.sync.transport`, wire formats are `remote.format`s, and framings implement `remote.sync.chunk`. `remote.sync.ws` is the WebSocket transport: a Ring handler (`wrap-sync`) on any adapter with Ring's WebSocket API, and clients for the JVM and JS, sending messages of any size in chunks. `disconnect!` closes a client's channel from the server - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `sg.flybot.pullable.remote.format`: the wire formats shared by the pull API and sync. These are transit+json (the default), EDN and transit+msgpack (JVM), plus CBOR through the optional `org.replikativ/boring` (`remote.format.cbor`, JVM and JS). Each takes the same `:handlers` for types it has no syntax for, and `negotiate` ranks an `Accept` header. Sync negotiates the format for each connection: over WebSockets through subprotocols (binary formats in binary frames, chunked when long), and over SSE through the stream's `format` parameter and each POST's `Content-Type`.
- `sg.flybot.pullable.remote.sync.sse`: a Server-Sent Events transport. The server pushes on an event stream and the client POSTs its messages. The Ring handler has sync and async arities and heartbeats, and the clients are the JDK's `HttpClient` and `fetch` (browsers and Node).
- `make-handler` and `wrap-api` take `:formats`, e.g. to speak CBOR or to use `:handlers`. A response that cannot be encoded is answered 500 with an `:encode-error`.
- `remote.client/connect` takes `:handlers`, and a `remote.format/Format` as its `:format`. `http/encode` and `http/decode` accept them too.

### Changed

- The pull API's formats now come from `remote.format`, and `Accept` q-values are honoured. Ties between equally weighted entries still go to the one listed first. A request body with an EDN or transit tag that has no handler is now a `:decode-error`, where transit used to pass it through.
- The pattern sandbox now comes from `sg.flybot.pullable.sandbox` in `lasagna-pattern`; behaviour is unchanged, but its error messages say "sandboxed patterns" instead of "remote patterns". Needs the next `lasagna-pattern` release - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- Writes use write keys, the arguments of `mutate!` as a lookup key. The value pattern reads the result back, a request can hold reads and several writes, and the schema checks writes as it checks reads. The old form is now a read, and a write result is no longer bound to the collection's symbol - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

  | Before | After |
  |---|---|
  | `{:posts {nil v}}` | `{:posts {[nil v] ?p}}` |
  | `{:posts {q v}}` | `{:posts {[q v] ?p}}` |
  | `{:posts {q nil}}` | `{:posts {[q nil] ?_}}` |
  | `(get r 'posts)` | `(get r 'p)` |

- A pattern that does not compile or does not fit the schema is `:invalid-pattern` (422), not `:schema-violation` (403), e.g. a predicate the sandbox refuses, a seq pattern on a map, a key that holds a variable, or a lookup key with a wrong value such as `{:id "1"}` where the schema wants an int. A key the schema does not declare stays 403 - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- Partial success covers writes: a write next to a detected error runs, and the response holds its bindings and `:errors` - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A pattern that does not match and also meets a detected error returns 422 with the match failure only. It returned 403, with the detected error listed first - [#73](https://github.com/flybot-sg/lasagna-pattern/issues/73).

### Removed

- `parse-mutation`, and the `:invalid-collection` error (404) - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

### Fixed

- With a `:schema`, a read such as `'{:user ?u}`, a write result and a match error returned data the schema does not declare. `remote` now drops it from reads and writes, and a match error holds no matched data. Needs the next `lasagna-pattern` release - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A `:data` fn that throws no longer gives the client an empty tree, which wiped its replica and had its offline changes refused: the tree is unavailable, as `sync` now handles it. `start` takes `:on-error` to report the exception - [#51](https://github.com/flybot-sg/lasagna-pattern/issues/51).
- A read of an error with `?_` or `{}`, e.g. `{:private ?_}`, returned 200: error detection walked only the paths of bound variables. It now returns the error - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- With a `:schema`, a refused read returned 200 and an empty map: the schema trimmed the `{:error ...}` value away before it was detected - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- An `{:error ...}` value from a collection lookup was matched against the pattern under its key. A nested pattern such as `{{:id 1} {:author {:name ?n}}}` returned 422 `:match-failure`, and the reads next to it were lost. The error now fails only its path, whatever the pattern under it - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- Error detection followed only the pattern's map keys. An error in a sequence element or under a form such as `(? :or ...)` was lost: `{:cols [{:a {:b ?x}} {:a ?y}]}` with an error as the first element returned 422, and `(? :or {:admin {:posts ?all}} ...)` with an error at `:admin` returned 200 `{all nil}`. The matcher now does not look inside an error. Each error it meets fails its own path, sequence positions included - [#73](https://github.com/flybot-sg/lasagna-pattern/issues/73).

## [0.1.8] - 2026-09-25

### Changed

- `lasagna-pattern` 0.1.3 → 0.1.4: an invalid lookup key fails with `:schema-violation` (403)
- `lasagna-collection` 0.1.1 → 0.1.5: `metosin/malli` is no longer a transitive dependency — add it to use a `:schema`, `validated` or `sample`

## [0.1.7] - 2026-08-28

### Added

- `:ex->error` option on `make-handler`/`wrap-api`/`execute`, hook receiving the original throwable and returning the wire error
- `default-ex->error`, the default exception → `:execution-error` conversion, composable from a custom hook

### Changed

- Remove `execute-mutation`'s redundant try/catch — `execute`'s catch is the single exception → wire-error conversion point (behavior unchanged)

## [0.1.6] - 2026-04-24

### Fixed

- `direct-satisfies?` regressions from 0.1.3, breaking `Wireable` / `Mutable` detection:
  - CLJS: always returned false — a function wrapper hid the protocol symbol from CLJS's `satisfies?` macro. Fixed by making `direct-satisfies?` a macro.
  - JVM: missed types extended via an interface (e.g. Malli schemas, reify over `malli.core.Schema`) — caused transit encoding to throw on `GET /api/_schema`. Fast path now falls through `supers` on direct-class miss.

## [0.1.5] - 2026-04-24

### Fixed

- Role-gate denials with patterns nesting more than one level past the role key now return the correct `:forbidden` (e.g. 403) instead of `:match-failure` (422). Example: `{:member {:posts/history {{:post/id 1} ?v}}}` against `{:member {:error {:type :forbidden}}}` — the matcher would previously descend past the error into nil and fail with "expected map, got nil" at the deepest level, masking the auth denial

### Changed

- `execute-read` now runs three steps: walk raw `data` along pattern var-paths to catch role-gate errors, trim the pattern at those paths, match the trimmed pattern, then walk the matcher's `:val` over the **trimmed** pattern's var-bindings for errors inside materialized data. Scoping the `:val` walk to trimmed bindings prevents re-reporting step-1 errors that map passthrough leaks into `:val`. Merges `data-errs` and `val-errs` for classification
- Data walk stops at any non-map value — ILookup implementations are not probed, preserving the single-invocation guarantee on happy paths
- Contract clarified: `{:error ...}` must live in plain data. Errors returned from `ILookup.valAt` remain invisible to detection and will still surface as `:match-failure` when the pattern descends past them

### Added

- `trim-pattern` (private fn) — removes pattern branches at detected error paths, returns nil when all branches are trimmed
- `detect-read-errors` (private fn) — walks raw `data` along var-paths through plain maps only

## [0.1.4] - 2026-04-24

### Changed

- `execute-read` invokes each ILookup at most once: the compiled pattern matches against data, then a post-match walk on the matcher's `:val` surfaces per-path errors without re-pulling from collections
- Drop error-covered bindings from partial-success read responses (previously leaked as `nil`, or as the error map itself when a var's path landed exactly on the error)
- Fold read-error detection, var filtering, and all-covered classification into a single pass via new private `classify-vars`

### Removed

- `detect-read-errors` and `classify-result` (private fns) — replaced by `classify-vars`

## [0.1.3] - 2026-04-22

### Changed

- Replace `(satisfies? coll/Wireable v)` with a faster `instance?` on the protocol's `:on-interface` combined with a `:impls`-map lookup, avoiding the class-ancestor walk that dominates `satisfies?`'s cost
- Remove redundant `prepare-for-wire` walk from `encode-response`; Wireable conversion now happens once in `success` via `normalize-value`

### Removed

- `prepare-for-wire` (private fn) — no remaining callers

## [0.1.2] - 2026-03-20

### Added

- `execute-read` walks var paths through data (including through ILookup) and detects errors via `:detect` config before pattern matching
- Pattern is trimmed at error paths, compiled against remaining structure, then classified as full success, partial success, or full failure
- Partial success returns successful bindings alongside an `:errors` array for failed paths (reads only — mutations remain all-or-nothing)
- `execute-mutation` detects path-level errors (e.g. role gates returning `{:error ...}`) before attempting `mutate!`
- Helpers: `extract-var-paths`, `trim-pattern`, `detect-path-error`, `detect-read-errors`, `classify-result`, `relevant-errors`
- Comprehensive RCT and deftest coverage: partial success, all-error, nested errors, ILookup errors, custom detect-fn, exceptions, schema violations

### Changed

- Shared `make-detect-fn` extracted from `execute-mutation` for use by both read and mutation paths
- Remote spec bumped to v0.3

## [0.1.1] - 2026-02-25

### Changed

- `parse-mutation` replaced hardcoded two-case `cond` with a recursive walk over single-key keyword maps until reaching the mutation leaf `{nil-or-map value}`
- Supports mutation patterns at arbitrary nesting depth (e.g. `{:a {:role/member {:posts {nil data}}}}`)
- All existing behaviour preserved

## [0.1.0] - 2026-02-19

### Added

- Ring handler (`make-handler`, `wrap-api`) for pull-based HTTP APIs
- Mutation detection via `parse-mutation` (read vs write routing)
- Content negotiation: Transit+JSON, Transit+msgpack, EDN
- Parameter substitution (`$params`)
- Security: predicate whitelist, depth limits, schema enforcement
- Error handling with configurable detection and HTTP status mapping
- Schema introspection endpoint (`/_schema`)
- JVM client (`connect`, `schema`, `url`)
- `execute` for in-process pattern evaluation
