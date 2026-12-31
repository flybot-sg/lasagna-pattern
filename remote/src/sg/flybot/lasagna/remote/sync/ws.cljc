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

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync :as sync])

  ;; fake sockets: anything `ring.websocket/send` accepts
  (defrecord FakeSocket [sent]
    ring.websocket.protocols/Socket
    (-open? [_] (not (keyword? (first @sent))))
    (-send [_ m] (swap! sent conj (if (instance? ByteBuffer m) (frame->data m) (str m))))
    (-ping [_ _]) (-pong [_ _])
    (-close [_ code _] (reset! sent [::closed code])))
  (defn socket [] (->FakeSocket (atom [])))
  (def srv (remote-sync/start {:registry (sync/registry)
                               :data     (constantly {:s (apply str (repeat 50 "y"))})}))
  (def framing (chunk/chunked {:size 16 :byte-size 40 :max-size 200}))
  (def h (handler srv {:framing framing}))
  (defn upgrade
    ([cid] (upgrade cid nil))
    ([cid protocols]
     {:headers (cond-> {"connection" "Upgrade" "upgrade" "websocket"}
                 protocols (assoc "sec-websocket-protocol" protocols))
      :query-string (str "client=" cid)}))
  (defn listen-as [cid & [protocols]] (:ring.websocket/listener (h (upgrade cid protocols))))
  (defn received [fmt sent]
    (format/decode fmt (second (reduce (fn [[st _] f] (chunk/reassemble framing st f)) [nil nil] sent))))
  (def tj (format/transit-json))

  ;; not an upgrade, no client id, or no format in common: 400
  (:status (h {:headers {}})) ;=> 400
  (:status (h (assoc (upgrade "a") :query-string ""))) ;=> 400
  (:status (h (upgrade "a" "json, xml"))) ;=> 400

  ;; the subprotocol names the format: the first offered that the server has
  (:ring.websocket/protocol (h (upgrade "a" "json, edn, transit+json"))) ;=> "edn"
  ;; offering none, the server's first, transit+json, with no subprotocol
  (contains? (h (upgrade "a")) :ring.websocket/protocol) ;=> false

  ;; messages both ways go in frames, here in chunks of 16
  (def s (socket))
  (def l (listen-as "t"))
  ((:on-open l) s)
  (run! #((:on-message l) s %)
        (chunk/frames framing 1 (format/encode tj {:type :subscribe :sub :x :pattern '{:s ?s}})))
  (count @(:sent s)) ;=>> #(> % 3)
  (received tj @(:sent s)) ;=>> {:type :snapshot :sub :x :result {'s string?}}
  (keys (remote-sync/clients srv)) ;=> ["t"]

  ;; closing the socket reports the client closed
  ((:on-close l) s 1000 "")
  (remote-sync/clients srv) ;=> {}

  ;; a binary format, in binary frames
  (def mp (format/transit-msgpack))
  (def sb (socket))
  (def lb (listen-as "b" "transit+msgpack"))
  ((:on-open lb) sb)
  (run! #((:on-message lb) sb (ByteBuffer/wrap %))
        (chunk/frames framing 1 (format/encode mp {:type :subscribe :sub :x :pattern '{:s ?s}})))
  (every? bytes? @(:sent sb)) ;=> true
  (received mp @(:sent sb)) ;=>> {:type :snapshot :sub :x :result {'s string?}}
  ;; where a text frame closes the socket with 1003
  ((:on-message lb) sb "{}")
  @(:sent sb) ;=> [::closed 1003]

  ;; a message that does not decode gets an error
  (def sx (socket))
  (def lx (listen-as "x"))
  ((:on-open lx) sx)
  ((:on-message lx) sx "[not transit")
  (received tj @(:sent sx)) ;=>> {:type :error :error {:type :bad-message}}

  ;; a client message over the size limit closes the socket with 1009
  (def s1 (socket))
  ((:on-message (listen-as "z")) s1 (apply str (repeat 201 "x")))
  @(:sent s1) ;=> [::closed 1009]

  ;; a chunk out of order with 1002
  (def s2 (socket))
  ((:on-message (listen-as "z")) s2 (second (chunk/frames framing 1 (apply str (repeat 40 "x")))))
  @(:sent s2) ;=> [::closed 1002]
  )

^:rct/test
(comment
  (= (let [srv (remote-sync/start {:registry (sg.flybot.lasagna.sync/registry)
                                   :data (constantly {})})
           r ((handler srv)
               {:headers {"connection" "Upgrade"
                          "upgrade" "websocket"
                          "host" "app.example"
                          "origin" "https://evil.example"}
                :query-string "client=x"})]
       {:upgraded (contains? r :ring.websocket/listener)
        :refused (boolean (some-> (:status r)
                                  (quot 100)
                                  (= 4)))})
     {:upgraded false :refused true})
  ;=> true
  (= (let [srv (remote-sync/start {:registry (sg.flybot.lasagna.sync/registry)
                                   :data (constantly {})})
           r ((handler srv {:allowed-origins #{"https://a.example"}})
               {:headers {"connection" "Upgrade"
                          "upgrade" "websocket"
                          "host" "app.example"
                          "origin" "https://a.example.evil.test"}
                :query-string "client=x"
                :session/key "victim"})]
       (contains? r :ring.websocket/listener))
     false)
  ;=> true
  (= (let [srv (remote-sync/start {:registry (sg.flybot.lasagna.sync/registry)
                                   :data (constantly {})})
           r ((handler srv)
               {:headers {"connection" "Upgrade"
                          "upgrade" "websocket"
                          "host" "app.example"
                          "origin" "null"}
                :query-string "client=x"
                :session/key "victim"})]
       {:upgraded (contains? r :ring.websocket/listener)
        :refused (boolean (some-> (:status r)
                                  (quot 100)
                                  (= 4)))})
     {:upgraded false :refused true})
  ;=> true
)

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

(defn transport
  "A `transport/Transport` opening WebSockets to `url` (`ws://` or
   `wss://`), with the client id in its `client` query parameter, offering
   the connection's formats as subprotocols. Options:
   - `:framing` — a `chunk/Framing`, the same as the server's (default
                  `(chunk/chunked)`). A message from the server over its
                  size limit, out of order, or of the other kind is
                  dropped."
  ([url] (transport url {}))
  ([url {:keys [framing]}]
   (let [framing (or framing (chunk/chunked))]
     (reify transport/Transport
       (open! [_ client-id formats {:keys [on-open on-message on-close]}]
         (let [url    (with-client-id url client-id)
               tokens (mapv format/token formats)
               closed (atom false)
               close! #(when (compare-and-set! closed false true) (on-close))
               ;; this socket's: its format, a message being reassembled
               ;; from chunks, and the ids of the frames sent
               fmt     (atom nil)
               chunks  (atom nil)
               next-id (counter)
               frame! (fn [frame]
                        (when-let [f @fmt]
                          (when (= (format/binary? f) (chunk/bytes?* frame))
                            (let [[state data] (chunk/reassemble framing @chunks frame)]
                              (reset! chunks state)
                              (when (and (some? data) (not (keyword? data)))
                                (let [msg (transport/decode f data)]
                                  (when-not (= ::transport/unreadable msg)
                                    (on-message msg))))))))
               frames (fn [msg]
                        (chunk/frames framing (next-id) (format/encode @fmt msg)))]
           #?(:clj
              (let [text     (StringBuilder.)
                    binary   (ByteArrayOutputStream.)
                    listener (reify WebSocket$Listener
                               (onOpen [_ ws]
                                 (.request ws 1)
                                 (if-let [f (chosen formats (.getSubprotocol ws))]
                                   (do (reset! fmt f)
                                       (on-open
                                        (reify transport/Channel
                                          (send! [_ msg]
                                            (let [fs (frames msg)]
                                              (locking ws
                                                (run! #(.join (if (bytes? %)
                                                                (.sendBinary ws (ByteBuffer/wrap %) true)
                                                                (.sendText ws ^String % true)))
                                                      fs))))
                                          (close! [_ reason]
                                            (.sendClose ws WebSocket/NORMAL_CLOSURE (str reason)))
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
                    builder  (.newWebSocketBuilder ^HttpClient @http-client)]
                (when (seq tokens)
                  (.subprotocols builder (first tokens) (into-array String (rest tokens))))
                (-> builder
                    (.buildAsync (URI. url) listener)
                    (.exceptionally (reify java.util.function.Function
                                      (apply [_ _] (close!) nil)))))
              :cljs
              (let [ws (js/WebSocket. url (clj->js tokens))]
                (set! (.-binaryType ws) "arraybuffer")
                (set! (.-onopen ws)
                      (fn [_]
                        (if-let [f (chosen formats (.-protocol ws))]
                          (do (reset! fmt f)
                              (on-open
                               (reify transport/Channel
                                 (send! [_ msg] (run! #(.send ws %) (frames msg)))
                                 (close! [_ reason] (.close ws 1000 (str reason)))
                                 (wire-format [_] f))))
                          (.close ws 1000 "No format in common"))))
                (set! (.-onmessage ws)
                      (fn [e]
                        (let [d (.-data e)]
                          (frame! (if (string? d) d (js/Uint8Array. d))))))
                (set! (.-onclose ws) (fn [_] (close!)))))))))))
