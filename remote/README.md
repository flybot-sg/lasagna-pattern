# remote

[![lasagna-remote](https://img.shields.io/clojars/v/sg.flybot/lasagna-remote.svg)](https://clojars.org/sg.flybot/lasagna-remote) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

Remote protocol for pattern-based APIs (GraphQL-like) over HTTP.

## Rationale

Building APIs typically requires defining schemas, writing resolvers, and maintaining separate query languages. This library lets you **send patterns directly over HTTP**:

- **No schema language** - Patterns are EDN, same as your Clojure code
- **Unified CRUD** - Same pattern syntax for queries and mutations
- **Thin transport** - Just serializes patterns and results
- **Client included** - Connect and query with a single function (JVM only)

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-remote {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-remote "RELEASE"]
```

## Usage

### Server

```clojure
(require '[sg.flybot.pullable.remote :as remote])

;; Define API function: ring-request → {:data :schema :errors :sample}
(defn my-api [ring-request]
  {:data   {:posts posts-collection
            :users users-collection}
   :schema {:posts [:vector Post]
            :users [:vector User]}
   :errors {:detect :error
            :codes  {:forbidden 403
                     :not-found 404}}})

;; Create Ring handler
(def handler (remote/make-handler my-api))

;; Or use as middleware on existing handler
(def app (-> other-handler
             (remote/wrap-api my-api {:path "/api"})))
```

### Client (JVM only)

```clojure
(require '[sg.flybot.pullable.remote.client :as client])

(def api (client/connect "http://localhost:8080/api"))

;; Pull patterns over HTTP
(api '{:posts ?all})
(api '{:posts {{:id 1} ?post}})
(api {:posts {nil {:title "New Post"}}})  ; mutations

;; Introspect schema
(client/schema api)
```

### Sync over WebSockets (optional)

With [`sync`](../sync) on the classpath, `sg.flybot.pullable.remote.sync` carries its messages between processes. Each pattern subscription stays up to date as the data changes, and `:replica` clients work offline.

The core namespace has no transport or wire format; both plug in:

| Namespace | Role | Provided |
|---|---|---|
| `remote.sync` | Server (`start`), client (`connect`): client ids, reconnecting, resuming | |
| `remote.sync.transport` | `Channel`, `Hub` and `Transport`: the protocols a transport implements and calls | |
| `remote.sync.ws` | WebSocket transport | Ring server, JVM and JS clients |
| `remote.sync.codec` | `Codec`: messages to text and back | `edn-codec` |
| `remote.sync.chunk` | `Framing`: text to frames and back, used by a transport | `chunked`, `whole` |

Another transport, e.g. Server-Sent Events for pushes with POSTs for client messages, reports its connections to the server's `Hub` and gives clients a `Transport`.

```clojure
(require '[sg.flybot.pullable.remote.sync :as remote-sync]
         '[sg.flybot.pullable.remote.sync.ws :as ws]
         '[sg.flybot.pullable.sync :as sync]
         '[sg.flybot.pullable.sync.server :as server])

;; server (CLJ): a sync.server, served over WebSockets
(def srv (remote-sync/start
          {:registry (sync/registry {:replica ... :source ...})
           :data     (fn [request] (role-tree (:session request)))   ; like api-fn's :data
           :accept   (fn [proposal cb] ... (cb {:result :ok}))}))

(def app (ws/wrap-sync other-handler srv {:path "/sync"}))

(server/notify! srv {:changes [['?_ :posts {:post/id 1}]]})   ; after you change data
(server/expire! srv 60000)                                    ; periodically
```

```clojure
(require '[sg.flybot.pullable.sync.connection :as conn])

;; client (CLJ and CLJS): a sync.connection that reconnects by itself
(def c (remote-sync/connect (ws/transport "wss://example.com/sync") {:replica (lww/replica {...})}))
(conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]} render! (fn [_]))
(conn/change! c :mine #(update-in % [:posts {:post/id 1} :likes] inc) (fn [_]))
```

- **Any Ring adapter with Ring's WebSocket API.** Jetty through `ring-jetty-adapter` 1.11+, or http-kit 2.8+.
- **Messages of any size.** With the default framing, `(chunk/chunked {:size 16384 :max-size 16777216})`, a message over `:size` characters (at most 48 KB of UTF-8) goes in several frames and is put back together on the other side, so server limits such as Jetty's default 64 KB do not apply. `:max-size` bounds what a client can make the server buffer; over it, the socket is closed with 1009, and a chunk out of order closes it with 1002. Pass the same `:framing` to `ws/wrap-sync` and `ws/transport`.
- **Clients are kept apart.** Each client names its own subscriptions, so the server keeps them as `[client-id sub]`. The client id comes from the `client` query parameter and is scoped to the Ring session.
- **Client ids must come from authenticated state. This is a requirement on you.** Whoever connects with a client's id takes over that client's socket: they receive its pushes, computed with its role tree, and can send changes as it. The default is only safe with `wrap-session` in front of the handler. Without Ring sessions, pass `:client-id` to `ws/wrap-sync`, built from your authentication, e.g. `(fn [req] (str (:user-id req) "/" (client-param req)))`.
- **The data tree comes from the upgrade request** and is rebuilt on every run, so a pattern sees exactly what the same session would see through `make-handler`. A tree that throws shows nothing.
- **Reconnecting.** When a socket closes, the client's subscriptions are detached on the server. The client reconnects with backoff, resumes from the version it holds and resends pending changes. Resuming is checked against what a snapshot would give under the client's current tree, so anything it may no longer see is dropped.
- **Wire format.** EDN text, by default. Values EDN has no syntax for, e.g. `java.time` ones, travel as tagged elements (`#time/date "2026-12-03"`) with the same `:handlers` on both sides (see [sync's README](../sync#types-edn-has-no-syntax-for)); a value with no handler fails where it is sent. Pass the same `:codec` to both sides for another format.
- **Permission changes.** A socket serves the tree of its upgrade request. A client that was offline when its access shrank drops what it lost when it reconnects. After a login, logout or role change, call `reconnect!` on the client, or `remote-sync/resync!` on the server for the clients you pick.

## API Function Contract

The function passed to `make-handler`/`wrap-api` receives a Ring request and returns:

```clojure
{:data   {...}     ; Map of collections/data (required)
 :schema {...}     ; Malli schema for validation (optional)
 :errors {...}     ; Error handling config (optional)
 :sample {...}}    ; Sample data for GET /_schema (optional)
```

### Error Handling

Collections return errors as data: `{:error {:type :forbidden :message "..."}}`

The `:errors` config tells the handler how to detect and translate these:

```clojure
{:detect :error           ; keyword: (get result :error)
                          ; or fn: (fn [result] error-map-or-nil)
 :codes {:forbidden 403   ; Map error :type to HTTP status
         :not-found 404
         :invalid   422}}
```

Role-gate errors must be plain data in the tree, for example `{:error {:type :forbidden}}`, so the pre-match walk sees them before the pattern descends. An error returned from inside an `ILookup` is only seen by the post-match walk: it is reported when the match succeeds, but a pattern that nests past it far enough for the match to fail returns `:match-failure` (422) instead of the mapped code.

**Mutations** are all-or-nothing — a detected error fails the entire mutation. Errors along the path (e.g., a role gate) are detected before attempting the mutation.

**Reads** support partial success — when some branches succeed and others contain detected errors, the response includes both the successful bindings and an `:errors` array for the failed paths. If all paths fail, the response is a full error.

Partial success applies to **reads only**. Mutations remain all-or-nothing.

Example:

```clojure
(def error-config
  {:detect :error
   :codes {:forbidden 403
           :not-found 404
           :invalid-mutation 422}})
```

## Wire Protocol

**Endpoints:**
- `POST /api` - Execute pull pattern
- `GET /api/_schema` - Schema introspection

**Content negotiation** via Accept/Content-Type:
- `application/transit+json` (default)
- `application/transit+msgpack`
- `application/edn`

**Request format:**
```clojure
{:pattern '{:posts ?all}
 :params {:user-id 123}}  ; optional, replaces $user-id in pattern
```

**Response format:**
```clojure
;; Success: just the bindings
{'all [{:id 1 :title "Hello"}]}

;; Error
{:errors [{:code :forbidden :reason "You don't own this post"}]}

;; Partial success (reads only): bindings + errors for failed paths
{'all [{:id 1 :title "Hello"}]
 :errors [{:code :forbidden :reason "Not authorized" :path [:private]}]}
```

## Pattern Syntax

Same as [pattern](../pattern) DSL, sent over the wire:

```clojure
'{:posts ?all}                           ; List
'{:posts {{:id 1} ?post}}                ; Read by key
{:posts {nil {:title "New"}}}            ; Create
{:posts {{:id 1} {:title "Updated"}}}    ; Update
{:posts {{:id 1} nil}}                   ; Delete
```

A pattern is a mutation when it is a chain of single-key maps ending in `{query value}` with no `?` variables in the value. A multi-key map is always a read, and a request carries at most one mutation.

## Security

Patterns are sandboxed: `:when` predicates are limited to a whitelist of type checks (`string?`, `int?`, ...), `fn` forms are rejected, nesting is capped at 100 levels, and with a `:schema` any undeclared key or invalid lookup key fails with `:schema-violation` (403).

## Public API

### Server (`sg.flybot.pullable.remote`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `make-handler` | `[api-fn]` or `[api-fn opts]` | Create Ring handler for pull API |
| `wrap-api` | `[handler api-fn]` or `[handler api-fn opts]` | Ring middleware that adds pull API |
| `parse-mutation` | `[pattern]` | Detect mutation in pattern → `{:path :query :value}` or nil |
| `execute` | `[api-fn pattern]` or `[api-fn pattern opts]` | Execute pattern directly (no HTTP) |
| `encode` | `[value format]` | Encode to bytes (for custom clients) |
| `decode` | `[bytes format]` | Decode from bytes (for custom clients) |

`make-handler` and `wrap-api` take `:path` (default `"/api"`) and `:ex->error`, a `(fn [throwable {:keys [pattern context]}] {:code _ :reason _})` that turns an exception thrown during a pull into the wire error; it must not throw, and the default returns `:execution-error` (500). `execute` takes `:ex->error` plus `:params`, `:resolve`, `:eval-fn`, and `:context`.

### Client (`sg.flybot.pullable.remote.client`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `connect` | `[url]` or `[url opts]` | Create client function for endpoint |
| `schema` | `[api-fn]` | Fetch schema from connected API |
| `url` | `[api-fn]` | Get URL of connected API |

Options: `{:format :transit-json, :client http-client}`

### Sync (`sg.flybot.pullable.remote.sync`, needs `lasagna-sync`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `start` | `[opts]` | A `server/Server` for remote clients, and the `transport/Hub` a transport serves (CLJ) |
| `clients` | `[srv]` | Connected clients: `{client-id request}` (CLJ) |
| `disconnect!` | `[srv client-id]` | Close a client's channel, e.g. when its session ends (CLJ) |
| `resync!` | `[srv pred]` or `[srv pred opts]` | Fresh snapshots for clients where `(pred client-id request)` (CLJ) |
| `connect` | `[transport opts]` | A `conn/Connection` over a `transport/Transport` (CLJ, CLJS) |
| `open?` / `client-id` | `[c]` | Connection state and id |
| `reconnect!` | `[c]` | A new channel now, e.g. after the session changed |
| `close!` | `[c]` | Close for good |

WebSockets (`sg.flybot.pullable.remote.sync.ws`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `wrap-sync` | `[handler srv]` or `[handler srv opts]` | Ring middleware at `:path`, default `"/sync"`; also `:client-id`, `:framing` (CLJ) |
| `handler` | `[srv]` or `[srv opts]` | Ring handler upgrading requests (CLJ) |
| `transport` | `[url]` or `[url opts]` | A client `Transport`; also `:framing` (CLJ, CLJS) |

## Development

All commands are run from the **repository root** (see [root README](../README.md) for full task list):

```bash
bb rct remote     # Run RCT tests only
bb test remote    # Run full Kaocha test suite (RCT + integration)
bb cljs-test remote  # Run the sync WebSocket client on node, against a JVM server
bb dev remote     # Start REPL
```
