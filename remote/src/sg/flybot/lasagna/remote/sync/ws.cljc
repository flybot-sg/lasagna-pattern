(ns sg.flybot.lasagna.remote.sync.ws
  "The WebSocket transport for `remote.sync`.

   Server (CLJ): Ring's WebSocket API, so it runs on any adapter that
   supports it (Jetty through `ring-jetty-adapter` 1.11+, http-kit 2.8+).
   Serve a `remote.sync/start` server with `wrap-sync` or `handler`.

   Client (CLJ and CLJS): `transport`, for `remote.sync/connect`: the JDK's
   `HttpClient` on the JVM, `js/WebSocket` in browsers and Node 22+.

   The wire format is negotiated with the WebSocket subprotocol: the client
   offers its formats' tokens (`remote.format/token`, e.g.
   `transit+json`), preferred first, and the server takes the first it
   has. A text format travels in text frames, a binary one in binary
   frames.

   Each message is one frame, or several when it is long (see
   `remote.sync.chunk`): servers limit the size of a message, Jetty to
   64 KB by default. Both sides must use the same `:framing`."
  (:require
   [sg.flybot.lasagna.remote.format :as format]
   [sg.flybot.lasagna.remote.sync.chunk :as chunk]
   [sg.flybot.lasagna.remote.sync.transport :as transport]
   #?(:clj [sg.flybot.lasagna.remote.sync :as remote-sync])
   #?(:clj [ring.websocket :as ws]))
  #?(:clj
     (:import
      [java.io ByteArrayOutputStream]
      [java.net URI URLEncoder]
      [java.net.http HttpClient WebSocket WebSocket$Listener]
      [java.nio ByteBuffer])))

#?(:clj
     (defn- with-port
       "`authority` (a host, perhaps with a port) with its port: when it names
      none, the default one of `scheme`."
       {:examples {["https" "app.example"] "app.example:443"
                   ["http" "app.example"] "app.example:80"
                   ["https" "app.example:8443"] "app.example:8443"
                   ["http" "[::1]"] "[::1]:80"}}
       [scheme authority]
       (if (re-find #":\d+$" authority)
         authority
         (str authority ({"http" ":80" "https" ":443"} scheme)))))

#?(:clj
     (defn- same-origin?
       "Whether `origin`, an Origin header, names the host and port of `host`,
      the Host header of the same request. The scheme only gives the default
      port: behind a proxy that ends TLS, the server does not see the
      browser's."
       {:examples {["https://app.example" "app.example"] true
                   ["https://app.example" "App.Example:443"] true
                   ["http://localhost:3000" "localhost:3000"] true
                   ["https://evil.example" "app.example"] false
                   ["https://other.app.example" "app.example"] false
                   ["https://app.example.org" "app.example"] false
                   ["http://app.example:3000" "app.example:8080"] false
                   ["https://app.example" "app.example:8443"] false
                   ["null" "app.example"] false
                   ["" "app.example"] false
                   ["https://app.example" nil] false}}
       [origin host]
       (let [[_ scheme authority] (re-matches #"(https?)://([^/]+)" origin)]
         (boolean (and authority
                       host
                       (.equalsIgnoreCase ^String (with-port scheme authority)
                                          ^String (with-port scheme host)))))))

#?(:clj
     (defn- origin-allowed?
       "Whether a request with `headers` may open a WebSocket: it has no Origin
      header (it is not from a browser), its origin is the one it was made
      to, or its origin is one of `allowed`."
       {:examples
          {[nil {"host" "app.example"}] true
           [nil {"host" "app.example" "origin" "https://app.example"}] true
           [nil {"host" "app.example" "origin" "https://evil.example"}] false
           [nil {"host" "app.example" "origin" "null"}] false
           [#{"https://a.example"}
            {"host" "app.example" "origin" "https://a.example"}]
             true
           [#{"https://a.example"}
            {"host" "app.example" "origin" "https://a.example.evil.test"}]
             false}}
       [allowed {:strs [origin host] :as _headers}]
       (or (nil? origin)
           (same-origin? origin host)
           (boolean (some #(= origin %) allowed)))))

(defn- counter
  "Frame ids for one socket: 1, 2, ..."
  []
  (let [n (atom 0)] #(swap! n inc)))

;;=============================================================================
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (defn- frame->data
     "A received frame as a string or bytes."
     [frame]
     (if (instance? ByteBuffer frame)
       (let [bb ^ByteBuffer frame
             bs (byte-array (.remaining bb))]
         (.get (.duplicate bb) bs)
         bs)
       (str frame))))

#?(:clj
   (defrecord SocketChannel [socket fmt framing next-id]
     transport/Channel
     (send! [_ msg]
       ;; encoded first: a value it cannot encode throws, sending nothing
       (let [fs (chunk/frames framing (next-id) (format/encode fmt msg))]
         ;; adapters do not allow concurrent sends, and the chunks of one
         ;; message go together
         (locking socket
           (when (ws/open? socket)
             ;; recovered here: a socket closing as we send has a client
             ;; that is gone, and must not stop the messages to the others
             (try (run! #(ws/send socket (if (bytes? %) (ByteBuffer/wrap %) %)) fs)
                  (catch java.io.IOException _ nil))))))
     (close! [_ reason]
       (when (ws/open? socket)
         (ws/close socket 1000 reason)))
     (wire-format [_] fmt)))

#?(:clj
   (defn- negotiate
     "The format of `fs` for upgrade `request`: the first subprotocol it
      offers that is one of theirs, or the first of `fs` when it offers
      none. Nil when it offers only others."
     [fs request]
     (if-let [offered (seq (ws/request-protocols request))]
       (some #(format/by-token fs %) offered)
       (first fs))))

#?(:clj
   (defn- listener
     "The Ring WebSocket listener serving `hub` (a `remote.sync/start`
      server) for upgrade `request`, in format `fmt`, or nil when it has no
      client id. Options:
      - `:client-id` — fn of the upgrade request returning the client's id
                       (default `remote.sync/default-client-id`)
      - `:framing`   — a `chunk/Framing`, the same as the clients' (default
                       `(chunk/chunked)`). A client message over its size
                       limit closes the socket with 1009, a chunk out of
                       order with 1002, a frame of the other kind (text for
                       a binary format, or the reverse) with 1003."
     [hub request fmt {:keys [client-id framing]
                       :or   {client-id remote-sync/default-client-id}}]
     (let [framing (or framing (chunk/chunked))]
       (when-let [cid (client-id request)]
         ;; one socket per listener: a message being reassembled from
         ;; chunks, and the ids of the frames sent
         (let [chunks  (atom nil)
               next-id (counter)
               channel #(->SocketChannel % fmt framing next-id)]
           {:on-open    (fn [socket] (transport/opened! hub cid request (channel socket)))
            :on-message (fn [socket frame]
                          (let [frame (frame->data frame)]
                            (if (not= (format/binary? fmt) (bytes? frame))
                              (ws/close socket 1003 "Unexpected frame type")
                              (let [[state data] (chunk/reassemble framing @chunks frame)]
                                (reset! chunks state)
                                (case data
                                  nil               nil
                                  ::chunk/too-large (ws/close socket 1009 "Message too large")
                                  ::chunk/bad-chunk (ws/close socket 1002 "Bad chunk")
                                  (transport/received! hub cid (transport/decode fmt data)))))))
            :on-close   (fn [socket _ _] (transport/closed! hub cid (channel socket)))
            :on-error   (fn [socket _] (transport/closed! hub cid (channel socket)))})))))

#?(:clj
     (defn handler
       "A Ring handler (sync and async arities) upgrading requests to sync
      WebSockets served by `hub`, in a format negotiated from the
      subprotocols the client offers (see `negotiate`), among the hub's
      `transport/formats`. Answers 400 to a request that is not a WebSocket
      upgrade, has no client id, or offers no format the hub has.

      Browsers send cookies with cross-site upgrades too, so the Origin
      header is checked: an upgrade whose Origin is not the host and port of
      its Host header is answered 403, and opens no WebSocket. One without
      an Origin header (from a client that is not a browser) is not refused
      for it. A proxy in front must pass on the Host the browser sent, or
      the origin must be allowed.

      Options as for `listener`, and:
      - `:allowed-origins` — a collection of the other origins to accept,
                             each a string exactly as browsers send it, e.g.
                             `#{\"https://app.example.com\"}` (default
                             none)"
       ([hub] (handler hub {}))
       ([hub opts]
        (letfn
          [(refuse [status msg]
             {:status status :headers {"Content-Type" "text/plain"} :body msg})
           (bad [msg] (refuse 400 msg))
           (respond [request]
             (cond
               (not (ws/upgrade-request? request))
                 (bad "Expected a WebSocket upgrade")
               (not (origin-allowed? (:allowed-origins opts)
                                     (:headers request)))
                 (refuse 403 "Origin not allowed")
               :else
                 (if-let [fmt (negotiate (transport/formats hub) request)]
                   (if-let [l (listener hub request fmt opts)]
                     (cond-> {:ring.websocket/listener l}
                       (seq (ws/request-protocols request))
                         (assoc :ring.websocket/protocol (format/token fmt)))
                     (bad "Expected a client id"))
                   (bad
                     "No subprotocol offered is a format this server has"))))]
          (fn
            ([request] (respond request))
            ([request respond-fn _raise] (respond-fn (respond request))))))))

#?(:clj
     (defn wrap-sync
       "Ring middleware serving `handler` at `:path` (default \"/sync\") and
      delegating every other request. Other options as for `handler`, which
      refuses upgrades from other origins than its own and those in
      `:allowed-origins`."
       ([next-handler hub] (wrap-sync next-handler hub {}))
       ([next-handler hub {:keys [path] :or {path "/sync"} :as opts}]
        (let [h (handler hub opts)]
          (fn
            ([request]
             (if (= path (:uri request)) (h request) (next-handler request)))
            ([request respond raise]
             (if (= path (:uri request))
               (h request respond raise)
               (next-handler request respond raise))))))))

;;=============================================================================
;; Client (CLJ and CLJS)
;;=============================================================================

(defn- with-client-id [url client-id]
  (str url (if (re-find #"\?" url) "&" "?") "client="
       #?(:clj  (URLEncoder/encode (str client-id) "UTF-8")
          :cljs (js/encodeURIComponent (str client-id)))))

#?(:clj
   (defonce ^:private http-client (delay (HttpClient/newHttpClient))))

(defn- chosen
  "The format of `formats` the server took: the one named by subprotocol
   `protocol`, or the first when it took none."
  [formats protocol]
  (if (seq protocol)
    (format/by-token formats protocol)
    (first formats)))

#?(:clj
     (defn- send-frame!
       "Send `frame`, a string or bytes, on the JDK's `ws`, and wait until it
      is sent. Throws a CompletionException when that fails."
       [^WebSocket ws frame]
       (.join (if (bytes? frame)
                (.sendBinary ws (ByteBuffer/wrap ^bytes frame) true)
                (.sendText ws ^String frame true)))))

#?(:clj
     (defn- socket-failure?
       "Whether `e`, thrown by joining the future of a send, came of the
      socket: its output is closed, or the connection broke."
       {:examples {[(java.util.concurrent.CompletionException.
                      (java.io.IOException. "Output closed"))]
                     true
                   [(java.util.concurrent.CompletionException.
                      (java.net.SocketException. "Connection reset"))]
                     true
                   [(java.util.concurrent.CompletionException.
                      (IllegalStateException. "Send pending"))]
                     false
                   [(java.util.concurrent.CompletionException. "none" nil)]
                     false}}
       [e]
       (instance? java.io.IOException (ex-cause e))))

#?(:clj
     (defn- well-formed?
       "Whether `frame`, a string or bytes, can travel in a WebSocket frame:
      bytes always, text when it has no surrogate without its other half,
      as it travels in UTF-8."
       {:examples {[""] true
                   ["plain"] true
                   [(str "a" (char 0xD83D) (char 0xDE00))] true
                   [(str "a" (char 0xD800) "b")] false
                   [(str "a" (char 0xD800))] false
                   [(byte-array [1 2])] true}}
       [frame]
       (or (bytes? frame)
           (.canEncode (.newEncoder java.nio.charset.StandardCharsets/UTF_8)
                       ^CharSequence frame))))

#?(:clj
     (defn- send-frames!
       "Send `fs`, the frames of one message, together on the JDK's `ws`. Drops
      what is left of them when the socket is closing, closed or broken.
      Throws, sending nothing, when one is not `well-formed?`, whatever the
      state of the socket."
       [ws fs]
       ;; checked first: the JDK reports it as an IOException, like a socket
       ;; that is closed
       (when-not (every? well-formed? fs)
         (throw (ex-info "Cannot send text that is not well-formed UTF-16" {})))
       (locking ws
         (try (run! #(send-frame! ws %) fs)
              (catch java.util.concurrent.CompletionException e
                (when-not (socket-failure? e) (throw e)))))))

(defn transport
  "A `transport/Transport` opening WebSockets to `url` (`ws://` or
   `wss://`), with the client id in its `client` query parameter, offering
   the connection's formats as subprotocols. `send!` on a channel whose
   socket is closing, closed or broken drops the message; it throws only for
   a value that cannot be put in the wire format. Options:
   - `:framing` — a `chunk/Framing`, the same as the server's (default
                  `(chunk/chunked)`). A message from the server over its
                  size limit, out of order, or of the other kind is
                  dropped."
  ([url] (transport url {}))
  ([url {:keys [framing]}]
   (let [framing (or framing (sg.flybot.lasagna.remote.sync.chunk/chunked))]
     (reify
       sg.flybot.lasagna.remote.sync.transport/Transport
         (open! [_ client-id formats {:keys [on-open on-message on-close]}]
           (let
             [url (with-client-id url client-id)
              tokens (mapv sg.flybot.lasagna.remote.format/token formats)
              closed (atom false)
              close! #(when (compare-and-set! closed false true) (on-close))
              ;; this socket's: its format, a message being reassembled
              ;; from chunks, and the ids of the frames sent
              fmt (atom nil)
              chunks (atom nil)
              next-id (counter)
              frame!
                (fn [frame]
                  (when-let [f @fmt]
                    (when (= (sg.flybot.lasagna.remote.format/binary? f)
                             (sg.flybot.lasagna.remote.sync.chunk/bytes?*
                               frame))
                      (let [[state data]
                              (sg.flybot.lasagna.remote.sync.chunk/reassemble
                                framing
                                @chunks
                                frame)]
                        (reset! chunks state)
                        (when (and (some? data) (not (keyword? data)))
                          (let
                            [msg (sg.flybot.lasagna.remote.sync.transport/decode
                                   f
                                   data)]
                            (when-not
                              (=
                                :sg.flybot.lasagna.remote.sync.transport/unreadable
                                msg)
                              (on-message msg))))))))
              frames (fn [msg]
                       (sg.flybot.lasagna.remote.sync.chunk/frames
                         framing
                         (next-id)
                         (sg.flybot.lasagna.remote.format/encode @fmt msg)))]
             #?(:clj
                  (let
                    [text (StringBuilder.)
                     binary (ByteArrayOutputStream.)
                     listener
                       (reify
                         WebSocket$Listener
                           (onOpen [_ ws]
                             (.request ws 1)
                             (if-let [f (chosen formats (.getSubprotocol ws))]
                               (do
                                 (reset! fmt f)
                                 (on-open
                                   (reify
                                     sg.flybot.lasagna.remote.sync.transport/Channel
                                       (send! [_ msg]
                                         (send-frames! ws (frames msg)))
                                       (close! [_ reason]
                                         (.sendClose ws
                                                     WebSocket/NORMAL_CLOSURE
                                                     (str reason)))
                                       (wire-format [_] f))))
                               (do (.abort ws) (close!))))
                           (onText [_ ws data last?]
                             (.append text data)
                             (when last?
                               (let [frame (str text)]
                                 (.setLength text 0)
                                 (frame! frame)))
                             (.request ws 1)
                             nil)
                           (onBinary [_ ws data last?]
                             (let [bs (byte-array (.remaining data))]
                               (.get data bs)
                               (.write binary bs))
                             (when last?
                               (let [frame (.toByteArray binary)]
                                 (.reset binary)
                                 (frame! frame)))
                             (.request ws 1)
                             nil)
                           (onClose [_ _ _ _] (close!) nil)
                           (onError [_ _ _] (close!)))
                     builder (.newWebSocketBuilder ^HttpClient @http-client)]
                    (when (seq tokens)
                      (.subprotocols builder
                                     (first tokens)
                                     (into-array String (rest tokens))))
                    (-> builder
                        (.buildAsync (URI. url) listener)
                        (.exceptionally (reify
                                          java.util.function.Function
                                            (apply [_ _] (close!) nil)))))
                :cljs
                  (let [ws (js/WebSocket. url (clj->js tokens))]
                    (set! (.-binaryType ws) "arraybuffer")
                    (set!
                      (.-onopen ws)
                      (fn [_]
                        (if-let [f (chosen formats (.-protocol ws))]
                          (do
                            (reset! fmt f)
                            (on-open
                              (reify
                                sg.flybot.lasagna.remote.sync.transport/Channel
                                  (send! [_ msg]
                                    (run! #(.send ws %) (frames msg)))
                                  (close! [_ reason]
                                    (.close ws 1000 (str reason)))
                                  (wire-format [_] f))))
                          (.close ws 1000 "No format in common"))))
                    (set! (.-onmessage ws)
                          (fn [e]
                            (let [d (.-data e)]
                              (frame! (if (string? d) d (js/Uint8Array. d))))))
                    (set! (.-onclose ws) (fn [_] (close!)))))))))))
