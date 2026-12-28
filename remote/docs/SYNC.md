# Sync over WebSockets or Server-Sent Events

With [`sync`](../../sync) on the classpath, `sg.flybot.lasagna.remote.sync` carries its messages between processes. Each pattern subscription stays up to date as the data changes, and `:replica` clients work offline.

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

## Functions

Sync (`sg.flybot.lasagna.remote.sync`, needs `lasagna-sync`):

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
