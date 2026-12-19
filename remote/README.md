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
(require '[sg.flybot.pullable.remote :as remote]
         '[sg.flybot.pullable.malli] ; lets :schema take Malli schemas
         '[malli.core :as m])

;; Define API function: ring-request → {:data :schema :errors :sample}
(defn my-api [ring-request]
  {:data   {:posts posts-collection
            :users users-collection}
   :schema (m/schema [:map
                      [:posts [:vector {:ilookup true} Post]]
                      [:users [:vector {:ilookup true} User]]])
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
(api '{:posts {[nil {:title "New Post"}] {:id ?id}}})  ; create, read back the id

;; Introspect schema
(client/schema api)
```

### Wire formats

The pull API and sync share their wire formats (`sg.flybot.pullable.remote.format`), and pick one by content negotiation:

| Format | Media type | Encodes to | Platforms |
|---|---|---|---|
| `transit-json` (default) | `application/transit+json` | text | CLJ, CLJS |
| `edn` | `application/edn` | text | CLJ, CLJS |
| `transit-msgpack` | `application/transit+msgpack` | bytes | CLJ |
| `remote.format.cbor/cbor` | `application/cbor` | bytes | CLJ, CLJS; needs [`org.replikativ/boring`](https://github.com/replikativ/boring) |

Each takes `:handlers` for types it has no syntax for, e.g. `java.time` values. The map has the same shape as `sync.edn` handlers, keyed by tag. A handled value travels as its tag and `:write` form in every format: an EDN tagged element, a transit tag, or a CBOR named tag. Sync formats are `:strict?`, so a value that is neither plain data nor handled fails where it is sent. The pull API's default formats are not strict and leave such values to the format, as before. Whatever the format, a tag with no handler fails to decode.

CBOR comes from `boring`, a beta library. It does not check that the input it decodes is canonical. Here, it decodes with tags and records it has no handler for refused, and its nesting depth is bounded.

### Sync over WebSockets or Server-Sent Events (optional)

With [`sync`](../sync) on the classpath, `sg.flybot.pullable.remote.sync` carries its messages between processes. Each pattern subscription stays up to date as the data changes, and `:replica` clients work offline.

The core namespace has no transport or wire format; both plug in:

| Namespace | Role | Provided |
|---|---|---|
| `remote.sync` | Server (`start`), client (`connect`): client ids, reconnecting, resuming | |
| `remote.sync.transport` | `Channel`, `Hub` and `Transport`: the protocols a transport implements and calls | |
| `remote.sync.ws` | WebSocket transport | Ring server, JVM and JS clients |
| `remote.sync.sse` | Server-Sent Events for pushes, a POST per client message | Ring server, JVM and JS clients |
| `remote.format` | `Format`: messages to text or bytes and back, negotiated per connection | transit+json, EDN, transit+msgpack; CBOR |
| `remote.sync.chunk` | `Framing`: messages to frames and back, used by a transport | `chunked`, `whole` |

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
;; or over Server-Sent Events: (sse/wrap-sync other-handler srv {:path "/sync"})

(server/notify! srv {:changes [['?_ :posts {:post/id 1}]]})   ; after you change data
(server/expire! srv 60000)                                    ; periodically
```

```clojure
(require '[sg.flybot.pullable.sync.connection :as conn])

;; client (CLJ and CLJS): a sync.connection that reconnects by itself
(def c (remote-sync/connect (ws/transport "wss://example.com/sync") {:replica (lww/replica {...})}))
;; or (sse/transport "https://example.com/sync")
(conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]} render! (fn [_]))
(conn/change! c :mine #(update-in % [:posts {:post/id 1} :likes] inc) (fn [_]))
```

- **WebSockets: any Ring adapter with Ring's WebSocket API.** Jetty through `ring-jetty-adapter` 1.11+, or http-kit 2.8+.
- **Server-Sent Events: plain HTTP**, for networks and proxies that do not pass WebSockets. The server pushes on an event stream (`GET`), and the client POSTs each message to the same URL. These are answered 202, or 409 when the client's stream is not open; the client then reconnects. The server needs an adapter that streams a `StreamableResponseBody`, such as Jetty. With the sync arity, each open stream holds a request thread. With the async arity (Jetty's `:async? true`), none. The server writes a comment every 15 s (`:heartbeat-ms`) so that a gone client is noticed and proxies keep the stream open. With several server processes, a client's POSTs must reach the one holding its stream, e.g. through sticky sessions. The JS client uses `fetch`, not `EventSource`, so it can send `:headers`. An event cannot carry a carriage return. The formats escape one inside a string, but EDN prints keywords and symbols as they are, so one with a carriage return in its name cannot be pushed in EDN over SSE; its subscription gets an `:encode` error. transit+json has no such limit.
- **The wire format is negotiated per connection.** The client offers its `:formats`, preferred first (default: transit+json, EDN, and transit+msgpack on the JVM), and the server takes the first one it has among its own `:formats`. Over WebSockets the offer is made as subprotocols (`transit+json`, `edn`, …), and a binary format travels in binary frames. Over SSE, events are text, so the stream negotiates among text formats: the offer goes in the `format` query parameter, and the server names its choice in a first `event: format`. Each POST names its own format with `Content-Type`. Pass the same `:handlers` to `remote-sync/start` and `remote-sync/connect`.
- **Messages of any size.** With the default framing, `(chunk/chunked {:size 16384 :byte-size 49152 :max-size 16777216})`, a message over `:size` characters (at most 48 KB of UTF-8), or over `:byte-size` bytes, goes in several frames and is put back together on the other side. Server limits such as Jetty's default 64 KB therefore do not apply. `:max-size` bounds what a client can make the server buffer; over it, the socket is closed with 1009. A chunk out of order closes it with 1002, and a frame of the wrong kind (text for a binary format) with 1003. Pass the same `:framing` to `ws/wrap-sync` and `ws/transport`. SSE events need no framing. A POST over `:max-size` bytes is answered 413, and a client closes a stream whose event, or a single line of it, goes over its `:max-size`.
- **Clients are kept apart.** Each client names its own subscriptions, so the server keeps them as `[client-id sub]`. The client id comes from the `client` query parameter and is scoped to the Ring session.
- **Client ids must come from authenticated state. This is a requirement on you.** Whoever connects with a client's id takes over that client's socket: they receive its pushes, computed with its role tree, and can send changes as it. The default is only safe with `wrap-session` in front of the handler. Without Ring sessions, pass `:client-id` to `ws/wrap-sync` or `sse/wrap-sync`, built from your authentication, e.g. `(fn [req] (str (:user-id req) "/" (client-param req)))`.
- **The data tree comes from the connection's request** (the WebSocket upgrade, or the event stream's `GET`) and is rebuilt on every run, so a pattern sees exactly what the same session would see through `make-handler`. A tree that is nil shows nothing. A tree that throws is *unavailable*: the client is sent none of its data and keeps what it holds, and its subscription and changes are answered `:unavailable` and sent again later. `start`'s `:on-error` reports the exception.
- **Reconnecting.** When a socket closes, the client's subscriptions are detached on the server. The client reconnects with backoff, resumes from the version it holds and resends pending changes. Resuming is checked against what a snapshot would give under the client's current tree, so anything it may no longer see is dropped.
- **Permission changes.** A connection serves the tree of its request. A client that was offline when its access shrank drops what it lost when it reconnects. After a login, logout or role change, call `reconnect!` on the client, or `remote-sync/resync!` on the server for the clients you pick.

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

[collection](../collection) reports its own refusals as `{:error {:type .. :message ..}}`: an API that sets its own `:detect` must also recognize that shape.

With `:detect`, the matcher does not look inside an error, wherever the pattern meets it: under a key, in a sequence or under `:or`, in plain data or from a collection lookup. Each error the matcher meets fails its own path, map keys and sequence positions included, and a variable whose value holds one is dropped. A variable takes its value whole, so an error inside that value that no matcher meets is returned as data.

A detected error fails its path only. When other paths succeed, the response holds their bindings and an `:errors` array for the failed paths. When every path fails, the response is a full error. A write is a path like the others: a refused write fails its path, and a write next to a failed path runs. A key that does not match or throws fails the whole request, see [Writes](docs/SPECIFICATION.md#writes).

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

**Content negotiation** via Accept/Content-Type (see [Wire formats](#wire-formats)):
- `application/transit+json` (default)
- `application/transit+msgpack`
- `application/edn`

`Accept` is ranked by q, then by order. A request that names none of the handler's formats gets the first one. To speak others, e.g. CBOR, or to use `:handlers`, give `make-handler` or `wrap-api` its `:formats`. A response its format cannot encode (with a strict format, a value that has no handler) is answered 500 with an `:encode-error`.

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

;; Partial success: bindings + errors for failed paths
{'all [{:id 1 :title "Hello"}]
 :errors [{:code :forbidden :reason "Not authorized" :path [:private]}]}
```

## Pattern Syntax

Same as [pattern](../pattern) DSL, sent over the wire:

```clojure
'{:posts ?all}                                        ; List
'{:posts {{:id 1} ?post}}                             ; Read by key
'{:posts {[nil {:title "New"}] {:id ?id}}}            ; Create, read back the id
'{:posts {[{:id 1} {:title "Updated"}] {:title ?t}}}  ; Update, read back the title
'{:posts {[{:id 1} nil] ?_}}                          ; Delete
```

A write is a lookup key `[query value]`, the arguments of [collection](../collection)'s `mutate!`: a nil query creates, a nil value deletes, two maps update. The value pattern reads the result back. One request can hold reads and writes on several paths. Any other key is a read, so a literal in a read is a condition, as in `match-fn`.

Writes in one request run in no fixed order, because a map pattern holds its keys in a hash map. Send writes that depend on each other, such as a create and then an update of the same item, in separate requests.

The schema checks writes as it checks reads, when the key schema declares them with `lookup-key-schema`:

```clojure
(require '[sg.flybot.pullable.collection.malli :as coll-malli])

[:posts [:vector {:ilookup (coll-malli/lookup-key-schema [:map [:id :int]]
                                                         {:query  [:map [:id :int]]
                                                          :create CreatePost
                                                          :update UpdatePost
                                                          :delete true})}
         Post]]
```

The key check runs before any lookup, so a write the schema refuses never runs. `{:ilookup true}` and `:any` accept every key, so they refuse no write. A write on a collection that is not `Mutable` gets a `:forbidden` error.

## Security

Patterns are sandboxed: `:when` predicates are limited to a whitelist of type checks (`string?`, `int?`, ...), `fn` forms are rejected, nesting is capped at 100 levels, and with a `:schema` an undeclared key or a lookup key of a form the schema does not take fails with `:schema-violation` (403), and a lookup key with a wrong value with `:invalid-pattern` (422). `remote` also drops from every response the data the schema does not declare, and a match error holds no matched data.

## Public API

### Server (`sg.flybot.pullable.remote`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `make-handler` | `[api-fn]` or `[api-fn opts]` | Create Ring handler for pull API |
| `wrap-api` | `[handler api-fn]` or `[handler api-fn opts]` | Ring middleware that adds pull API |
| `execute` | `[api-fn pattern]` or `[api-fn pattern opts]` | Execute pattern directly (no HTTP) |
| `encode` | `[value format]` | Encode to bytes (for custom clients) |
| `decode` | `[bytes format]` | Decode from bytes (for custom clients) |

`make-handler` and `wrap-api` take `:path` (default `"/api"`), `:formats` (default `default-formats`, the `remote.format` ones) and `:ex->error`, a `(fn [throwable {:keys [pattern context]}] {:code _ :reason _})` that turns an exception thrown during a pull into the wire error; it must not throw, and the default returns `:execution-error` (500). `execute` takes `:ex->error` plus `:params`, `:resolve`, `:eval-fn`, and `:context`.

### Client (`sg.flybot.pullable.remote.client`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `connect` | `[url]` or `[url opts]` | Create client function for endpoint |
| `schema` | `[api-fn]` | Fetch schema from connected API |
| `url` | `[api-fn]` | Get URL of connected API |

Options: `{:format :transit-json, :handlers handlers, :client http-client}`. `:format` may also be a `remote.format/Format`, e.g. CBOR. `:handlers` are the same as the server's, for the types it sends. A tag with no handler fails to decode.

### Sync (`sg.flybot.pullable.remote.sync`, needs `lasagna-sync`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `start` | `[opts]` | A `server/Server` for remote clients, and the `transport/Hub` a transport serves; also `:formats`, `:handlers` (CLJ) |
| `clients` | `[srv]` | Connected clients: `{client-id request}` (CLJ) |
| `disconnect!` | `[srv client-id]` | Close a client's channel, e.g. when its session ends (CLJ) |
| `resync!` | `[srv pred]` or `[srv pred opts]` | Fresh snapshots for clients where `(pred client-id request)` (CLJ) |
| `connect` | `[transport opts]` | A `conn/Connection` over a `transport/Transport`; also `:formats`, `:handlers` (CLJ, CLJS) |
| `open?` / `client-id` | `[c]` | Connection state and id |
| `reconnect!` | `[c]` | A new channel now, e.g. after the session changed |
| `close!` | `[c]` | Close for good |

WebSockets (`sg.flybot.pullable.remote.sync.ws`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `wrap-sync` | `[handler srv]` or `[handler srv opts]` | Ring middleware at `:path`, default `"/sync"`; also `:client-id`, `:framing` (CLJ) |
| `handler` | `[srv]` or `[srv opts]` | Ring handler upgrading requests (CLJ) |
| `transport` | `[url]` or `[url opts]` | A client `Transport`; also `:framing` (CLJ, CLJS) |

Server-Sent Events (`sg.flybot.pullable.remote.sync.sse`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `wrap-sync` | `[handler srv]` or `[handler srv opts]` | Ring middleware at `:path`, default `"/sync"`; also `:client-id`, `:max-size`, `:heartbeat-ms` (CLJ) |
| `handler` | `[srv]` or `[srv opts]` | Ring handler: `GET` event stream, `POST` messages (CLJ) |
| `transport` | `[url]` or `[url opts]` | A client `Transport`; also `:headers`, `:credentials` (CLJS), `:max-size` (CLJ, CLJS) |

Formats (`sg.flybot.pullable.remote.format`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `formats` | `[]` or `[opts]` | The default formats, preferred first; `:handlers`, `:strict?` |
| `transit-json` / `edn` / `transit-msgpack` | `[]` or `[opts]` | One format; `transit-msgpack` is CLJ only |
| `cbor/cbor` | `[]` or `[opts]` | CBOR, in `remote.format.cbor`; needs `org.replikativ/boring` |
| `negotiate` | `[formats accept]` | The format an `Accept` header asks for |
| `by-media-type` / `by-token` | `[formats s]` | The format a `Content-Type`, or a subprotocol, names |

## Development

All commands are run from the **repository root** (see [root README](../README.md) for full task list):

```bash
bb rct remote     # Run RCT tests only
bb test remote    # Run full Kaocha test suite (RCT + integration)
bb cljs-test remote  # Run the sync WebSocket and SSE clients on node, against a JVM server
bb dev remote     # Start REPL
```
