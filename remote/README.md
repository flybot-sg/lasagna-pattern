# remote

[![lasagna-remote](https://img.shields.io/clojars/v/sg.flybot/lasagna-remote.svg)](https://clojars.org/sg.flybot/lasagna-remote) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

Remote protocol for pattern-based APIs (GraphQL-like) over HTTP.

## Rationale

A client sends a [pattern](../pattern) over HTTP. The server matches it against its data and returns the bindings:

- **No query language**: a pattern is EDN, like your Clojure code.
- **Reads and writes**: one pattern syntax for both.
- **Server side**: remote replaces the `$params`, sandboxes the pattern and checks it against the schema. Then it runs the writes, matches the reads and trims the result to the schema. A failed path gives a partial success.
- **Client included**: one function connects and queries (JVM only).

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
(require '[sg.flybot.lasagna.remote :as remote]
         '[sg.flybot.lasagna.pattern.malli :as pm])

;; api-fn: a Ring request to {:data :schema :errors :sample}
(defn my-api [ring-request]
  {:data   {:posts posts-collection
            :users users-collection}
   :schema (pm/schema [:map  ; what a client may ask, see Schema below
                       [:posts [:or [:vector Post] [:map-of ById Post]]]
                       [:users [:vector User]]])})

;; Create Ring handler
(def handler (remote/make-handler my-api))

;; Or use as middleware on existing handler
(def app (-> other-handler
             (remote/wrap-api my-api {:path "/api"})))
```

### Client (JVM only)

```clojure
(require '[sg.flybot.lasagna.remote.client :as client])

(def api (client/connect "http://localhost:8080/api"))

;; Pull patterns over HTTP
(api '{:posts ?all})
(api '{:posts {{:id 1} ?post}})
(api '{:posts {[nil {:title "New Post"}] {:id ?id}}})  ; create, read back the id

;; Introspect schema
(client/schema api)
```

### Wire formats

The pull API and sync use the formats of `sg.flybot.lasagna.remote.format`. Each request or connection picks one by content negotiation:

| Format | Media type | Encodes to | Platforms |
|---|---|---|---|
| `transit-json` (default) | `application/transit+json` | text | CLJ, CLJS |
| `edn` | `application/edn` | text | CLJ, CLJS |
| `transit-msgpack` | `application/transit+msgpack` | bytes | CLJ |
| `remote.format.cbor/cbor` | `application/cbor` | bytes | CLJ, CLJS; needs [`org.replikativ/boring`](https://github.com/replikativ/boring) |

Each format takes `:handlers`, keyed by tag, for the types it has no syntax for:

```clojure
{'time/instant {:type  java.time.Instant          ; a class, or a JS constructor
                :write str                        ; value to a form the format has
                :read  #(java.time.Instant/parse %)}}
```

A handled value travels as its tag and its `:write` form: an EDN tagged element, a transit tag, or a CBOR named tag. A `:strict?` format throws on a value that is neither plain data nor handled. Sync formats are strict. The pull API's default formats are not: transit, for example, writes a record as a map. Every format throws when it decodes a tag with no handler.

CBOR comes from `boring`, a beta library. It does not check that its input is canonical. The CBOR format refuses tags and records with no handler, and limits the nesting depth.

### Sync over WebSockets or Server-Sent Events (optional)

With [`sync`](../sync) on the classpath, `sg.flybot.lasagna.remote.sync` carries its messages between processes. Each pattern subscription stays up to date as the data changes, and `:replica` clients work offline.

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
(require '[sg.flybot.lasagna.remote.sync :as remote-sync]
         '[sg.flybot.lasagna.remote.sync.ws :as ws]
         '[sg.flybot.lasagna.sync :as sync]
         '[sg.flybot.lasagna.sync.server :as server])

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
(require '[sg.flybot.lasagna.sync.connection :as conn])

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
 :schema (pm/schema [...]) ; What a client may ask (optional)
 :errors {...}     ; Error handling config (optional)
 :sample {...}}    ; Sample data for GET /_schema (optional)
```

### Error Handling

A collection refuses a read or a write by returning an [error value](../collection/README.md#errors), `(coll/error :forbidden "...")`. Put one in `:data` to refuse a path, for example for a role the request lacks.

The `:codes` of the `:errors` config map an error `:type` of your own to an HTTP status, e.g. `{:codes {:rate-limited 429}}`. See [Error Codes](docs/SPECIFICATION.md#error-codes) for the status of each response.

The matcher does not look inside an error, in plain data or from a lookup. Each error it meets fails its own path, and a [partial success](docs/SPECIFICATION.md#partial-success) reports it:

- A variable whose pattern meets an error binds nothing.
- `:or` and `:case` try an alternative that meets an error last: `(? :or {:admin {:u ?u}} {:member {:u ?u}})` reads `:member` when `:admin` is an error.
- Under `:not`, an error fails its path.
- A test of an error, such as `{:role :admin}` where `:role` is an error, fails the reads with that error.
- A variable binds its value whole, so an error inside that value is not in `:errors`. It comes back as data, or a schema trims it.

## Wire Protocol

**Endpoints:**
- `POST /api` - Execute pull pattern
- `GET /api/_schema` - Schema introspection

**Content negotiation** picks one of the [wire formats](#wire-formats) by `Content-Type` and `Accept`. The handler ranks `Accept` by q, then by order. A request that names none of its formats gets the first one. To speak others, such as CBOR, or to use `:handlers`, give `make-handler` or `wrap-api` its `:formats`. A response its format cannot encode gets an `:encode-error`: 500, or 200 when a write ran.

**Request format:**
```clojure
{:pattern '{:posts ?all}
 :params {:user-id 123}}  ; replaces $user-id in pattern, which fails without it
```

**Response format:**
```clojure
;; Success: just the bindings
{'all [{:id 1 :title "Hello"}]}

;; Error
{:errors [{:code :forbidden :reason "Not authorized" :path [:private]}]}

;; Partial success: bindings + errors for failed paths
{'all [{:id 1 :title "Hello"}]
 :errors [{:code :forbidden :reason "Not authorized" :path [:private]}]}
```

## Pattern Syntax

The [pattern](../pattern) syntax, sent as EDN:

```clojure
'{:posts ?all}                                        ; List
'{:posts {{:id 1} ?post}}                             ; Read by key
'{:posts {[nil {:title "New"}] {:id ?id}}}            ; Create, read back the id
'{:posts {[{:id 1} {:title "Updated"}] {:title ?t}}}  ; Update, read back the title
'{:posts {[{:id 1} nil] ?_}}                          ; Delete
```

A write key `[query value]` holds the arguments of [collection](../collection/README.md#write-keys)'s `mutate!`. The value pattern reads the result back. A write key is the only key of its map, so one request writes some keys and reads others. Any other key is a read, so a literal in a read is a condition, as in `match-fn`. [Writes](docs/SPECIFICATION.md#writes) says when a write runs and where a write key may sit.

### Schema

Without `:schema`, nothing is checked: a client can read and write everything. `:schema` lists what a client may ask. The keys of a `:map-of` are the reads and writes of a collection:

```clojure
(def Post       [:map [:id :int] [:title :string] [:author :string]])
(def ById       [:map {:closed true} [:id :int]])
(def CreatePost [:map {:closed true} [:title :string]])
(def UpdatePost [:map {:closed true} [:title {:optional true} :string]])

{:schema
 (pm/schema
  [:map
   [:posts
    [:or
     [:vector Post]                        ; {:posts ?all}
     [:map-of
      [:orn
       [:read   ById]                      ; {{:id 1} ?post}
       [:create [:tuple :nil CreatePost]]  ; {[nil {:title "New"}] ?post}
       [:update [:tuple ById UpdatePost]]  ; {[{:id 1} {:title "Updated"}] ?post}
       [:delete [:tuple ById :nil]]]       ; {[{:id 1} nil] ?_}
      Post]]]])}                           ; what each of them returns, but true for a delete
```

Call `pm/schema` once, around the whole API, or once per key of a plain root map. Only the plain map can be edited, e.g. with `dissoc` to remove a role: on the result of `pm/schema`, `dissoc` throws.

The names, such as `:read`, are for the reader: `pm/schema` does not check them, and an `:or` without names works too.

- **An undeclared write**: without the delete line, a delete gets `:schema-violation` (403). `remote` checks the whole request first, so none of its writes runs.
- **A hidden field**: `Post` does not declare `:password`, so no response has it. A pattern that names it gets `:schema-violation` (403).
- **A read-only field**: `:author` is in `Post` only, so a client reads it and cannot write it. `:closed` refuses such a field in a write. Without `:closed`, the write saves it.
- **No check**: `:any`, and a `:map` with no fields, accept every read and every write.
- **A missing `pm/schema`**, or a `:schema` that is nil or false: each pull gets `:execution-error` (500), and no write runs.

When one key gives a list and another gives an item, use a `:map-of` for each:

```clojure
[:members
 [:or
  [:map-of ByProject [:vector Member]]
  [:map-of member-keys Member]]]
```

### Check a schema

`scan` lists what a client can do at each path, and warns about what is too open. It is for the REPL and the tests, on the JVM, and needs `metosin/malli`. With `:close` in place of `:closed` in `UpdatePost` above:

```clojure
(require '[sg.flybot.lasagna.remote.malli :refer [scan]])

(scan schema)
;=> {:allowed  {[:posts] #{:list :read :create :update :delete}}
;    :warnings [{:path    [:posts]
;                :form    [:map {:close true} [:title {:optional true} :string]]
;                :problem "a client can send fields that this schema does not declare, and the collection receives them"}]}
```

Compare `:allowed` with the expected value in a test: it fails when a change of the schema allows a new list or a new write. A correct schema can have warnings.

## Security

Remote compiles each pattern in the [sandbox](../pattern/README.md#untrusted-patterns-sgflybotlasagnapatternsandbox):

- `:when` takes only whitelisted predicates (`string?`, `integer?`, ...).
- A `fn` form fails with `:invalid-pattern`.
- A pattern nested deeper than 100 levels fails.
- With a `:schema`, an undeclared key fails with `:schema-violation` (403), and so does a lookup key of a form the key schema does not take. A lookup key with a wrong value fails with `:invalid-pattern` (422).

`remote` also drops from every response the data the schema does not declare, and a match error holds no matched data.

## Public API

### Server (`sg.flybot.lasagna.remote`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `make-handler` | `[api-fn]` or `[api-fn opts]` | Create Ring handler for pull API |
| `wrap-api` | `[handler api-fn]` or `[handler api-fn opts]` | Ring middleware that adds pull API |
| `execute` | `[api-fn pattern]` or `[api-fn pattern opts]` | Run a pattern without HTTP |
| `encode` | `[value format]` | Encode to bytes (for custom clients) |
| `decode` | `[bytes format]` | Decode from bytes (for custom clients) |

`make-handler` and `wrap-api` take:

- `:path`, default `"/api"`.
- `:formats`, default `(remote.format/formats {:strict? false})`.
- `:ex->error`, a `(fn [throwable {:keys [pattern context]}] {:code _ :reason _})`. It turns an exception thrown during a pull into the wire error, and must not throw. The default returns `:execution-error` (500).

`execute` takes `:ex->error`, `:params`, `:resolve`, `:eval-fn` and `:context`.

### Client (`sg.flybot.lasagna.remote.client`)

| Function | Signature | Description |
|----------|-----------|-------------|
| `connect` | `[url]` or `[url opts]` | Create client function for endpoint |
| `schema` | `[api-fn]` | Fetch schema from connected API |
| `url` | `[api-fn]` | Get URL of connected API |

Options: `{:format :transit-json, :handlers handlers, :client http-client}`. `:format` may also be a `remote.format/Format`, e.g. CBOR. Give the same `:handlers` as the server.

### Sync (`sg.flybot.lasagna.remote.sync`, needs `lasagna-sync`)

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

WebSockets (`sg.flybot.lasagna.remote.sync.ws`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `wrap-sync` | `[handler srv]` or `[handler srv opts]` | Ring middleware at `:path`, default `"/sync"`; also `:client-id`, `:framing` (CLJ) |
| `handler` | `[srv]` or `[srv opts]` | Ring handler upgrading requests (CLJ) |
| `transport` | `[url]` or `[url opts]` | A client `Transport`; also `:framing` (CLJ, CLJS) |

Server-Sent Events (`sg.flybot.lasagna.remote.sync.sse`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `wrap-sync` | `[handler srv]` or `[handler srv opts]` | Ring middleware at `:path`, default `"/sync"`; also `:client-id`, `:max-size`, `:heartbeat-ms` (CLJ) |
| `handler` | `[srv]` or `[srv opts]` | Ring handler: `GET` event stream, `POST` messages (CLJ) |
| `transport` | `[url]` or `[url opts]` | A client `Transport`; also `:headers`, `:credentials` (CLJS), `:max-size` (CLJ, CLJS) |

Formats (`sg.flybot.lasagna.remote.format`):

| Function | Signature | Description |
|----------|-----------|-------------|
| `formats` | `[]` or `[opts]` | The default formats, preferred first; `:handlers`, `:strict?` |
| `transit-json` / `edn` / `transit-msgpack` | `[]` or `[opts]` | One format; `transit-msgpack` is CLJ only |
| `cbor/cbor` | `[]` or `[opts]` | CBOR, in `remote.format.cbor`; needs `org.replikativ/boring` |
| `negotiate` | `[formats accept]` | The format an `Accept` header asks for |
| `by-media-type` / `by-token` | `[formats s]` | The format a `Content-Type`, or a subprotocol, names |

## Development

Run from the repository root:

```bash
bb rct remote     # Run RCT tests only
bb test remote    # Run the full Kaocha suite (RCT and integration)
bb cljs-test remote  # Run the sync WebSocket and SSE clients on node, against a JVM server
bb dev remote     # Start REPL
```
