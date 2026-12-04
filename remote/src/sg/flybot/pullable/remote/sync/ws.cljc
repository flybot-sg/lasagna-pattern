(ns sg.flybot.pullable.remote.sync.ws
  "The WebSocket transport for `remote.sync`.

   Server (CLJ): Ring's WebSocket API, so it runs on any adapter that
   supports it (Jetty through `ring-jetty-adapter` 1.11+, http-kit 2.8+).
   Serve a `remote.sync/start` server with `wrap-sync` or `handler`.

   Client (CLJ and CLJS): `transport`, for `remote.sync/connect`: the JDK's
   `HttpClient` on the JVM, `js/WebSocket` in browsers and Node 22+.

   Each message is one text frame, or several when it is long (see
   `remote.sync.chunk`): servers limit the size of a text message, Jetty
   to 64 KB by default. Both sides must use the same `:framing`."
  (:require
   [sg.flybot.pullable.remote.sync.chunk :as chunk]
   [sg.flybot.pullable.remote.sync.transport :as transport]
   #?(:clj [sg.flybot.pullable.remote.sync :as remote-sync])
   #?(:clj [ring.websocket :as ws]))
  #?(:clj
     (:import
      [java.net URI URLEncoder]
      [java.net.http HttpClient WebSocket WebSocket$Listener])))

(defn- counter
  "Frame ids for one socket: 1, 2, ..."
  []
  (let [n (atom 0)] #(swap! n inc)))

;;=============================================================================
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (defrecord SocketChannel [socket framing next-id]
     transport/Channel
     (send! [_ text]
       (let [fs (chunk/frames framing (next-id) text)]
         ;; adapters do not allow concurrent sends, and the chunks of one
         ;; message go together
         (locking socket
           (when (ws/open? socket)
             ;; recovered here: a socket closing as we send has a client
             ;; that is gone, and must not stop the messages to the others
             (try (run! #(ws/send socket %) fs)
                  (catch java.io.IOException _ nil))))))
     (close! [_ reason]
       (when (ws/open? socket)
         (ws/close socket 1000 reason)))))

#?(:clj
   (defn listener
     "The Ring WebSocket listener serving `hub` (a `remote.sync/start`
      server) for upgrade `request`, or nil when it has no client id.
      Options:
      - `:client-id` — fn of the upgrade request returning the client's id
                       (default `remote.sync/default-client-id`)
      - `:framing`   — a `chunk/Framing`, the same as the clients' (default
                       `(chunk/chunked)`). A client message over its size
                       limit closes the socket with 1009, a chunk out of
                       order with 1002."
     [hub request {:keys [client-id framing]
                   :or   {client-id remote-sync/default-client-id}}]
     (let [framing (or framing (chunk/chunked))]
       (when-let [cid (client-id request)]
         ;; one socket per listener: a message being reassembled from
         ;; chunks, and the ids of the frames sent
         (let [chunks  (atom nil)
               next-id (counter)
               channel #(->SocketChannel % framing next-id)]
           {:on-open    (fn [socket] (transport/opened! hub cid request (channel socket)))
            :on-message (fn [socket frame]
                          (let [[state text] (chunk/reassemble framing @chunks (str frame))]
                            (reset! chunks state)
                            (case text
                              nil               nil
                              ::chunk/too-large (ws/close socket 1009 "Message too large")
                              ::chunk/bad-chunk (ws/close socket 1002 "Bad chunk")
                              (transport/received! hub cid text))))
            :on-close   (fn [socket _ _] (transport/closed! hub cid (channel socket)))
            :on-error   (fn [socket _] (transport/closed! hub cid (channel socket)))})))))

#?(:clj
   (defn handler
     "A Ring handler (sync and async arities) upgrading requests to sync
      WebSockets served by `hub`. Answers 400 to a request that is not a
      WebSocket upgrade or has no client id. Options as for `listener`."
     ([hub] (handler hub {}))
     ([hub opts]
      (letfn [(respond [request]
                (if-let [l (when (ws/upgrade-request? request) (listener hub request opts))]
                  {:ring.websocket/listener l}
                  {:status  400
                   :headers {"Content-Type" "text/plain"}
                   :body    "Expected a WebSocket upgrade with a client id"}))]
        (fn
          ([request] (respond request))
          ([request respond-fn _raise] (respond-fn (respond request))))))))

#?(:clj
   (defn wrap-sync
     "Ring middleware serving `handler` at `:path` (default \"/sync\") and
      delegating every other request. Other options as for `listener`."
     ([next-handler hub]
      (wrap-sync next-handler hub {}))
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
  (require '[sg.flybot.pullable.sync :as sync]
           '[sg.flybot.pullable.remote.sync.codec :as codec])

  ;; fake sockets: anything `ring.websocket/send` accepts
  (defrecord FakeSocket [sent]
    ring.websocket.protocols/Socket
    (-open? [_] (not (keyword? (first @sent))))
    (-send [_ m] (swap! sent conj (str m)))
    (-ping [_ _]) (-pong [_ _])
    (-close [_ code _] (reset! sent [::closed code])))
  (defn socket [] (->FakeSocket (atom [])))
  (def edn (codec/edn-codec))
  (def srv (remote-sync/start {:registry (sync/registry)
                               :data     (constantly {:s (apply str (repeat 50 "y"))})}))
  (def framing (chunk/chunked {:size 16 :max-size 200}))
  (def h (handler srv {:framing framing}))
  (defn upgrade [cid] {:headers {"connection" "Upgrade" "upgrade" "websocket"}
                       :query-string (str "client=" cid)})
  (def listen-as (fn [cid] (:ring.websocket/listener (h (upgrade cid)))))

  ;; not an upgrade, or no client id: 400
  (:status (h {:headers {}})) ;=> 400
  (:status (h (assoc (upgrade "a") :query-string ""))) ;=> 400

  ;; messages both ways go in frames, here in chunks of 16
  (def s (socket))
  (def l (listen-as "t"))
  ((:on-open l) s)
  (run! #((:on-message l) s %)
        (chunk/frames framing 1 (codec/encode edn {:type :subscribe :sub :x :pattern '{:s ?s}})))
  (count @(:sent s)) ;=>> #(> % 3)
  (codec/decode edn (second (reduce (fn [[st _] f] (chunk/reassemble framing st f)) [nil nil] @(:sent s))))
  ;=>> {:type :snapshot :sub :x :result {'s string?}}
  (keys (remote-sync/clients srv)) ;=> ["t"]

  ;; closing the socket reports the client closed
  ((:on-close l) s 1000 "")
  (remote-sync/clients srv) ;=> {}

  ;; a client message over the size limit closes the socket with 1009
  (def s1 (socket))
  ((:on-message (listen-as "z")) s1 (apply str (repeat 201 "x")))
  @(:sent s1) ;=> [::closed 1009]

  ;; a chunk out of order with 1002
  (def s2 (socket))
  ((:on-message (listen-as "z")) s2 (second (chunk/frames framing 1 (apply str (repeat 40 "x")))))
  @(:sent s2) ;=> [::closed 1002]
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

(defn transport
  "A `transport/Transport` opening WebSockets to `url` (`ws://` or
   `wss://`), with the client id in its `client` query parameter. Options:
   - `:framing` — a `chunk/Framing`, the same as the server's (default
                  `(chunk/chunked)`). A message from the server over its
                  size limit, or out of order, is dropped."
  ([url] (transport url {}))
  ([url {:keys [framing]}]
   (let [framing (or framing (chunk/chunked))]
     (reify transport/Transport
       (open! [_ client-id {:keys [on-open on-text on-close]}]
         (let [url    (with-client-id url client-id)
               closed (atom false)
               close! #(when (compare-and-set! closed false true) (on-close))
               ;; this socket's: a message being reassembled from chunks,
               ;; and the ids of the frames sent
               chunks  (atom nil)
               next-id (counter)
               frame! (fn [frame]
                        (let [[state text] (chunk/reassemble framing @chunks frame)]
                          (reset! chunks state)
                          (when (string? text)
                            (on-text text))))]
           #?(:clj
              (let [buf      (StringBuilder.)
                    listener (reify WebSocket$Listener
                               (onOpen [_ ws]
                                 (.request ws 1)
                                 (on-open
                                  (reify transport/Channel
                                    (send! [_ text]
                                      (let [fs (chunk/frames framing (next-id) text)]
                                        (locking ws (run! #(.join (.sendText ws % true)) fs))))
                                    (close! [_ reason]
                                      (.sendClose ws WebSocket/NORMAL_CLOSURE (str reason))))))
                               (onText [_ ws data last?]
                                 (.append buf data)
                                 (when last?
                                   (let [frame (str buf)]
                                     (.setLength buf 0)
                                     (frame! frame)))
                                 (.request ws 1)
                                 nil)
                               (onClose [_ _ _ _] (close!) nil)
                               (onError [_ _ _] (close!)))]
                (-> (.newWebSocketBuilder ^HttpClient @http-client)
                    (.buildAsync (URI. url) listener)
                    (.exceptionally (reify java.util.function.Function
                                      (apply [_ _] (close!) nil)))))
              :cljs
              (let [ws (js/WebSocket. url)]
                (set! (.-onopen ws)
                      (fn [_]
                        (on-open
                         (reify transport/Channel
                           (send! [_ text] (run! #(.send ws %) (chunk/frames framing (next-id) text)))
                           (close! [_ reason] (.close ws 1000 (str reason)))))))
                (set! (.-onmessage ws) (fn [e] (frame! (.-data e))))
                (set! (.-onclose ws) (fn [_] (close!)))))))))))
