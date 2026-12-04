(ns sg.flybot.pullable.remote.sync
  "WebSocket transport for `lasagna-sync`. Optional: needs
   `sg.flybot/lasagna-sync` on the classpath.

   ## Server (CLJ)

   Uses Ring's WebSocket API, so it runs on any adapter that supports it
   (Jetty through `ring-jetty-adapter` 1.11+, http-kit 2.8+).

   ```clojure
   (require '[sg.flybot.pullable.remote.sync :as remote-sync]
            '[sg.flybot.pullable.sync.server :as server])

   (def srv (remote-sync/start
             {:registry (sync/registry {:replica ... :source ...})
              :accept   (fn [proposal cb] ... (cb {:result :ok}))
              :data     (fn [request] (role-tree (:session request)))}))

   (def app (remote-sync/wrap-sync my-handler srv {:path \"/sync\"}))

   ;; srv is a sync.server: notify!, expire! and the rest work on it
   (server/notify! srv {:changes [['?_ :posts {:post/id 1}]]})
   ```

   Each client names its own subscriptions. The server keeps them as
   `[client-id sub]`, so two clients can both use `:mine`, and a client can
   only address its own. A client's id comes from the `client` query
   parameter, scoped to its Ring session (see `default-client-id`). Tying
   the id to authenticated state is a requirement on you: use Ring sessions
   or pass `:client-id`.

   When a socket closes, its client's subscriptions are detached: they keep
   recording history so a reconnecting client resumes from the version it
   holds. Call `server/expire!` periodically to drop the ones that never
   come back.

   ## Client (CLJ and CLJS)

   ```clojure
   (def c (remote-sync/connect \"wss://example.com/sync\"
                               {:replica (lww/replica {...})}))
   ;; c is a sync.connection: subscribe!, change! and the rest work on it
   (conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
                    render! (fn [_]))
   ```

   The connection reconnects with backoff and, each time it opens, calls
   `resubscribe!`: subscriptions resume from the version they hold and
   pending changes are resent. Messages sent while it is closed are dropped;
   `resubscribe!` covers them.

   ## Wire format

   One EDN text frame per message, the same on both sides; a long one goes
   in several frames (see `frames`). Patterns, symbols, sets, `#uuid` and
   `#inst` travel as they are. For other types, e.g. `java.time` values,
   pass the same `:handlers` (see `sg.flybot.pullable.sync.edn`) to both
   sides, and to `sync/registry` and the client's stores: each type is
   written as an EDN tagged element, `#tag form`. Sending a value with no
   handler fails on the sending side. Pass `:encode` and `:decode` to both
   sides to use another format altogether."
  (:require
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.edn :as sync-edn]
   #?(:clj [sg.flybot.pullable.sync.server :as server])
   #?(:clj [ring.websocket :as ws])
   #?(:clj [ring.util.codec :as codec]))
  #?(:clj
     (:import
      [java.net URI URLEncoder]
      [java.net.http HttpClient WebSocket WebSocket$Listener]
      [java.util.concurrent CompletableFuture TimeUnit])))

;;=============================================================================
;; Wire format
;;=============================================================================

(defn write-edn
  "A message as an EDN string, with `sync.edn` handlers."
  ([msg] (write-edn msg nil))
  ([msg handlers] (sync-edn/write msg {:handlers handlers})))

(defn read-edn
  "A message from an EDN string, with `sync.edn` handlers."
  ([s] (read-edn s nil))
  ([s handlers] (sync-edn/read s {:handlers handlers})))

^:rct/test
(comment
  ;; patterns, namespaced maps as keys, sets, uuids survive the trip
  (def msg {:type :change :sub :mine :change-id #uuid "00000000-0000-0000-0000-000000000001"
            :delta {[:posts {:post/id 1} :tags] {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
            :pattern '{:posts {{:post/id 1} (?p :when string?)}}})
  (= msg (read-edn (write-edn msg))) ;=> true
  (binding [*print-length* 1] (= msg (read-edn (write-edn msg)))) ;=> true
  )

;;=============================================================================
;; Chunking
;;=============================================================================

(def default-chunk-size
  "Characters per frame: at most 48 KB of UTF-8, under the 64 KB text
   message limit common in servers (e.g. Jetty's default)."
  16384)

(def default-max-message-size
  "Characters a reassembled message may have, 16M."
  16777216)

(def ^:private mark
  "Starts a chunk frame; never the first character of EDN or JSON."
  "\u001e")

(defn- high-surrogate? [c]
  (let [n #?(:clj (int c) :cljs (.charCodeAt c 0))]
    (<= 0xD800 n 0xDBFF)))

(defn- pieces
  "`text` in pieces of at most `size` characters, never splitting a
   surrogate pair (half of one cannot be sent as text)."
  [text size]
  (loop [start 0 acc []]
    (if (>= start (count text))
      acc
      (let [end (min (count text) (+ start (max 2 size)))
            end (if (and (< end (count text)) (high-surrogate? (nth text (dec end))))
                  (dec end)
                  end)]
        (recur end (conj acc (subs text start end)))))))

(defn frames
  "The frames that carry `text`: itself when it fits in `size`, otherwise
   chunks `<mark><id>:<i>:<n>:<piece>`."
  [text id size]
  (if (<= (count text) size)
    [text]
    (let [ps (pieces text size)
          n  (count ps)]
      (into [] (map-indexed (fn [i p] (str mark id ":" i ":" n ":" p))) ps))))

(defn reassemble
  "Feed one received frame. Returns `[state text]`: `text` is a whole
   message, or nil while one is incomplete. `state` starts nil. A frame
   that does not continue the message being reassembled, or a message over
   `max-size` characters, gives `[nil ::too-large]` or `[nil ::bad-chunk]`."
  [state frame max-size]
  (if-not (and (pos? (count frame)) (= mark (subs frame 0 1)))
    (if (> (count frame) max-size) [nil ::too-large] [nil frame])
    (let [[_ id i n piece] (re-find #"(?s)^.([^:]*):(\d+):(\d+):(.*)$" frame)
          i     (some-> i parse-long)
          n     (some-> n parse-long)
          state (if (= 0 i) {:id id :n n :parts [] :size 0} state)]
      (cond
        (not (and i n (pos? n) (= id (:id state)) (= n (:n state)) (= i (count (:parts state)))))
        [nil ::bad-chunk]

        (> (+ (:size state) (count piece)) max-size)
        [nil ::too-large]

        :else
        (let [state (-> state (update :parts conj piece) (update :size + (count piece)))]
          (if (= n (count (:parts state)))
            [nil (apply str (:parts state))]
            [state nil]))))))

^:rct/test
(comment
  ;; short messages go as they are
  (frames "{:a 1}" 7 100) ;=> ["{:a 1}"]

  ;; long ones in chunks, never splitting the surrogate pair of an emoji
  (def text (apply str (repeat 7 "é😀x")))   ; 28 chars
  (def fs (frames text 7 5))
  (every? #(.startsWith ^String % "\u001e7:") fs) ;=> true
  (some #(high-surrogate? (last %)) fs) ;=> nil
  (defn feed [fs max-size]
    (reduce (fn [[st _] f]
              (let [[_ t :as r] (reassemble st f max-size)]
                (if (keyword? t) (reduced r) r)))
            [nil nil] fs))
  (feed fs 1000) ;=> [nil text]

  ;; incomplete, then complete
  (first (reassemble nil (first fs) 1000)) ;=>> {:id "7" :n 7}

  ;; out of order, or over the limit
  (reassemble nil (second fs) 1000) ;=> [nil ::bad-chunk]
  (feed fs 10) ;=> [nil ::too-large]
  (reassemble nil "{:a 1}" 3) ;=> [nil ::too-large]
  (reassemble nil "\u001egarbage" 100) ;=> [nil ::bad-chunk]
  )

;;=============================================================================
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (defn default-client-id
     "The client's id: the `client` query parameter, scoped to the Ring
      session key when there is one. Nil without a `client` parameter.

      The client id must be tied to authenticated state: whoever connects
      with a client's id takes over its socket, receives its pushes
      (computed with its tree) and can send changes as it. Without a Ring
      session (`wrap-session` before the handler), the id is only what the
      client sent; then pass `:client-id` to `start`, deriving it from your
      authentication, e.g. `(str user-id \"/\" client-param)`."
     [request]
     (when-let [client (some-> (:query-string request) codec/form-decode (as-> p (when (map? p) (get p "client"))))]
       (if-let [session (:session/key request)]
         (str session "/" client)
         client))))

#?(:clj
   (defn- send-text!
     "Send `text` on `socket`, in frames of `chunk-size`, numbered by
      `next-id` if chunked. Sends are serialised per socket, since adapters
      do not allow concurrent sends, and so are the chunks of one message."
     [socket next-id chunk-size text]
     (let [fs (frames text (next-id) chunk-size)]
       (locking socket
         (when (ws/open? socket)
           ;; recovered here: a socket closing as we send has a client that
           ;; is gone, and must not stop the messages to the others
           (try (run! #(ws/send socket %) fs)
                (catch java.io.IOException _ nil)))))))

#?(:clj
   (defn- own? [cid id]
     (and (vector? id) (= 2 (count id)) (= cid (first id)))))

#?(:clj
   (defprotocol SocketServer
     "The WebSocket side of a server made by `start`."
     (clients [srv]
       "Connected clients: `{client-id upgrade-request}`.")
     (disconnect! [srv client-id]
       "Close the client's socket, e.g. when its session ends. Its
        subscriptions are detached, and the client reconnects (with a new
        upgrade request) unless it was closed for good.")
     (listener [srv request]
       "The Ring WebSocket listener for upgrade `request`, or nil when it
        has no client id. See `handler`.")))

#?(:clj
   (defn start
     "A `server/Server` that serves WebSocket clients, and a `SocketServer`:
      `server/notify!`, `server/expire!` and the rest work on it. Options:
      - `:registry`  — a `sync/registry` (required)
      - `:data`      — fn of the Ring upgrade request returning the client's
                       data tree, e.g. its role tree (required). Called on
                       every run of the client's subscriptions; if it
                       throws, the client sees nothing.
      - `:accept`    — as for `server/start`
      - `:client-id` — fn of the upgrade request returning the client's id
                       (default `default-client-id`)
      - `:handlers`  — `sync.edn` handlers for values EDN has no syntax
                       for; the same as the clients' and the registry's
      - `:encode`/`:decode` — message <-> string (default EDN with
                       `:handlers`)
      - `:chunk-size` — characters per WebSocket frame; longer messages go
                        in chunks (default `default-chunk-size`)
      - `:max-message-size` — characters a client's message may have
                        (default `default-max-message-size`); over it, the
                        socket is closed with 1009

      Subscription ids in the registry are `[client-id sub]`."
     [{:keys [registry data accept client-id handlers encode decode chunk-size max-message-size]
       :or   {client-id default-client-id
              chunk-size default-chunk-size max-message-size default-max-message-size}}]
     (assert (fn? data) "start needs a :data function of the request")
     (let [encode  (or encode #(write-edn % handlers))
           decode  (or decode #(read-edn % handlers))
           clients (atom {}) ; client-id -> {:socket :request}, held here only
           next-id (let [n (atom 0)] #(swap! n inc))
           send    (fn [{id :sub :as msg}]
                     (when (and (vector? id) (= 2 (count id)))
                       (when-let [socket (get-in @clients [(first id) :socket])]
                         (let [msg  (assoc msg :sub (second id))
                               text (try (encode msg)
                                         ;; e.g. a value with no handler: the
                                         ;; client hears of it, nothing else fails
                                         (catch Exception e
                                           (encode {:type :error :sub (:sub msg)
                                                    :error {:type :encode :message (ex-message e)}})))]
                           (send-text! socket next-id chunk-size text)))))
           inner   (server/start (cond-> {:registry registry :send send}
                                   accept (assoc :accept accept)))
           bad-message
           (fn [socket sub message]
             (send-text! socket next-id chunk-size
                         (encode {:type :error :sub sub :error {:type :bad-message :message message}})))
           attach!
           (fn [cid socket request]
             (let [[old _] (swap-vals! clients assoc cid {:socket socket :request request})]
               ;; the same client on a new socket: the old one is done
               (when-let [prev (get-in old [cid :socket])]
                 (when (and (not (identical? prev socket)) (ws/open? prev))
                   (ws/close prev 1000 "Replaced by a new connection")))))
           closed!
           (fn [cid socket]
             (let [[old _] (swap-vals! clients (fn [m] (if (identical? socket (get-in m [cid :socket])) (dissoc m cid) m)))]
               (when (identical? socket (get-in old [cid :socket]))
                 (server/detach! inner (filter #(own? cid %) (sync/subscriptions (server/registry inner)))))))
           ;; the subscriber's data: rebuilt from the upgrade request on
           ;; every run
           data-thunk
           (fn [request]
             (fn []
               ;; recovered here, failing closed: a tree that fails to build
               ;; shows nothing, and cannot stop the pushes to others
               (try (data request)
                    (catch Exception _ nil))))
           on-text
           (fn [cid request socket text]
             ;; the text is untrusted: whatever fails to decode is refused
             (let [msg (try (decode text) (catch Exception _ ::unreadable))]
               (if-not (and (map? msg) (keyword? (:type msg)))
                 (bad-message socket (when (map? msg) (:sub msg)) "Not a sync message")
                 ;; malformed fields are refused by sync's own message check
                 (server/receive! inner
                                  (assoc msg :sub [cid (:sub msg)])
                                  (cond-> {}
                                    (= :subscribe (:type msg)) (assoc :data (data-thunk request)))))))]
       (reify
         server/Server
         (registry [_] (server/registry inner))
         (receive! [_ msg] (server/receive! inner msg))
         (receive! [_ msg opts] (server/receive! inner msg opts))
         (resync! [_ pred] (server/resync! inner pred))
         (resync! [_ pred opts] (server/resync! inner pred opts))
         (detach! [_ ids] (server/detach! inner ids))
         (expire! [_ ttl] (server/expire! inner ttl))
         (notify! [_] (server/notify! inner))
         (notify! [_ opts] (server/notify! inner opts))

         SocketServer
         (clients [_] (update-vals @clients :request))
         (disconnect! [_ cid]
           (when-let [socket (get-in @clients [cid :socket])]
             (ws/close socket 1000 "Disconnected by the server")))
         (listener [_ request]
           (when-let [cid (client-id request)]
             ;; a message being reassembled from chunks
             (let [chunks (atom nil)]
               {:on-open    (fn [socket] (attach! cid socket request))
                :on-message (fn [socket frame]
                              (let [[state text] (reassemble @chunks (str frame) max-message-size)]
                                (reset! chunks state)
                                (case text
                                  nil         nil
                                  ::too-large (ws/close socket 1009 "Message too large")
                                  ::bad-chunk (bad-message socket nil "Bad chunk")
                                  (on-text cid request socket text))))
                :on-close   (fn [socket _ _] (closed! cid socket))
                :on-error   (fn [socket _] (closed! cid socket))})))))))

#?(:clj
   (defn handler
     "A Ring handler (sync and async arities) upgrading requests to sync
      WebSockets. Answers 400 to a request that is not a WebSocket upgrade or
      has no client id."
     [srv]
     (letfn [(respond [request]
               (if-let [l (when (ws/upgrade-request? request) (listener srv request))]
                 {:ring.websocket/listener l}
                 {:status  400
                  :headers {"Content-Type" "text/plain"}
                  :body    "Expected a WebSocket upgrade with a client id"}))]
       (fn
         ([request] (respond request))
         ([request respond-fn _raise] (respond-fn (respond request)))))))

#?(:clj
   (defn wrap-sync
     "Ring middleware serving `handler` at `:path` (default \"/sync\") and
      delegating every other request."
     ([next-handler srv]
      (wrap-sync next-handler srv {}))
     ([next-handler srv {:keys [path] :or {path "/sync"}}]
      (let [h (handler srv)]
        (fn
          ([request]
           (if (= path (:uri request)) (h request) (next-handler request)))
          ([request respond raise]
           (if (= path (:uri request))
             (h request respond raise)
             (next-handler request respond raise))))))))

#?(:clj
   (defn resync!
     "Send fresh snapshots to every subscription of the connected clients
      for which `(pred client-id upgrade-request)` is true, e.g. those of a
      session whose role changed; see `sync/resync-where`. With `:data`, a
      fn of `[client-id upgrade-request]`, each one's data becomes its
      result; otherwise the server's `:data` fn keeps rebuilding it.

      A client that is not connected is not resynced: resubscribing gives
      it its new data tree but, if it resumes, keeps what it holds. Close
      the sockets of sessions whose access shrinks (`disconnect!`), or
      resync on reconnect."
     ([srv pred]
      (resync! srv pred {}))
     ([srv pred {:keys [data]}]
      (let [cs  (clients srv)
            hit (set (for [[cid request] cs :when (pred cid request)] cid))]
        (server/resync! srv
                        (fn [id] (and (vector? id) (contains? hit (first id))))
                        (if data
                          {:data (fn [[cid _]] (data cid (get cs cid)))}
                          {}))))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.sync.server :as server])

  ;; client ids
  (default-client-id {:query-string "client=abc"}) ;=> "abc"
  (default-client-id {:query-string "client=abc" :session/key "s1"}) ;=> "s1/abc"
  (default-client-id {:query-string "other=1"}) ;=> nil
  (default-client-id {}) ;=> nil

  ;; a server with fake sockets: anything `ring.websocket/send` accepts
  (defrecord FakeSocket [sent]
    ring.websocket.protocols/Socket
    (-open? [_] true)
    ;; keeps messages decoded, chunk frames as they are
    (-send [_ m] (swap! sent conj (let [m (str m)] (if (.startsWith m "\u001e") m (read-edn m)))))
    (-ping [_ _]) (-pong [_ _])
    (-close [_ _ _] (reset! sent ::closed)))
  (defn socket [] (->FakeSocket (atom [])))
  (def db (atom {:n 1}))
  (def srv (start {:registry (sync/registry) :data (fn [req] {:n (:n @db) :who (:who req)})}))
  (def h (handler srv))
  (defn upgrade [cid] {:headers {"connection" "Upgrade" "upgrade" "websocket"}
                       :query-string (str "client=" cid) :who cid})
  (def listen-as (fn [cid] (:ring.websocket/listener (h (upgrade cid)))))

  ;; not an upgrade, or no client id: 400
  (:status (h {:headers {}})) ;=> 400
  (:status (h (assoc (upgrade "a") :query-string ""))) ;=> 400

  ;; two clients use the same subscription id, each with its own data
  (def a (socket))
  (def b (socket))
  (def la (listen-as "a"))
  (def lb (listen-as "b"))
  ((:on-open la) a)
  ((:on-open lb) b)
  ((:on-message la) a (write-edn {:type :subscribe :sub :mine :pattern '{:who ?w}}))
  ((:on-message lb) b (write-edn {:type :subscribe :sub :mine :pattern '{:who ?w}}))
  (map :result @(:sent a)) ;=> '[{w "a"}]
  (map :result @(:sent b)) ;=> '[{w "b"}]
  (sync/subscriptions (server/registry srv)) ;=> #{["a" :mine] ["b" :mine]}
  (keys (clients srv)) ;=>> (fn [ks] (= #{"a" "b"} (set ks)))

  ;; pushes reach the right socket, with the client's own id
  ((:on-message la) a (write-edn {:type :subscribe :sub :n :pattern '{:n ?n}}))
  (swap! db update :n inc)
  (server/notify! srv)
  (map (juxt :type :sub) @(:sent a)) ;=> [[:snapshot :mine] [:snapshot :n] [:push :n]]

  ;; a message that is not one gets an error, nothing else happens
  ((:on-message lb) b "{:no-type 1")
  (-> @(:sent b) peek :error :type) ;=> :bad-message

  ;; the same client on a new socket replaces the old one
  (def a2 (socket))
  ((:on-open (listen-as "a")) a2)
  @(:sent a) ;=> ::closed
  ;; the old socket closing then does not detach the new one's subscriptions
  ((:on-close la) a 1000 "")
  (get-in (server/registry srv) [::sync/subs ["a" :mine] :detached-at]) ;=> nil

  ;; the current socket closing detaches them, so the client can resume
  ((:on-close lb) b 1000 "")
  (number? (get-in (server/registry srv) [::sync/subs ["b" :mine] :detached-at])) ;=> true
  (keys (clients srv)) ;=> ["a"]

  ;; a client message over :max-message-size closes the socket
  (def small (start {:registry (sync/registry) :data (constantly {}) :max-message-size 10}))
  (def s1 (socket))
  ((:on-message (:ring.websocket/listener ((handler small) (upgrade "z")))) s1 (apply str (repeat 20 "x")))
  @(:sent s1) ;=> ::closed

  ;; long server messages go in chunks
  (def tiny (start {:registry (sync/registry) :data (constantly {:s (apply str (repeat 50 "y"))}) :chunk-size 16}))
  (def s2 (socket))
  (def lt (:ring.websocket/listener ((handler tiny) (upgrade "t"))))
  ((:on-open lt) s2)
  ((:on-message lt) s2 (write-edn {:type :subscribe :sub :x :pattern '{:s ?s}}))
  (count @(:sent s2)) ;=>> #(> % 3)
  (read-edn (second (reduce (fn [[st _] f] (reassemble st f 1000)) [nil nil] @(:sent s2))))
  ;=>> {:type :snapshot :sub :x :result {'s string?}}

  ;; resync! by client
  (reset! (:sent a2) [])
  (resync! srv (fn [cid _] (= "a" cid)))
  (map (juxt :type :sub) @(:sent a2)) ;=>> (fn [ms] (= #{[:snapshot :mine] [:snapshot :n]} (set ms)))
  )

;;=============================================================================
;; Client (CLJ and CLJS)
;;=============================================================================

(defn- with-client-id [url client-id]
  (str url (if (re-find #"\?" url) "&" "?") "client="
       #?(:clj  (URLEncoder/encode (str client-id) "UTF-8")
          :cljs (js/encodeURIComponent (str client-id)))))

(defn- after-ms [ms f]
  #?(:clj  (.execute (CompletableFuture/delayedExecutor ms TimeUnit/MILLISECONDS) f)
     :cljs (js/setTimeout f ms)))

#?(:clj
   (defonce ^:private http-client (delay (HttpClient/newHttpClient))))

(defn- open-socket
  "Open a WebSocket to `url`. Calls `on-open` with a send fn, taking the
   frames of one message, and a close fn; `on-text` with every text frame;
   and `on-close` once, when it closes or fails to open."
  [url {:keys [on-open on-text on-close]}]
  (let [closed (atom false)
        close! #(when (compare-and-set! closed false true) (on-close))]
    #?(:clj
       (let [buf      (StringBuilder.)
             listener (reify WebSocket$Listener
                        (onOpen [_ ws]
                          (.request ws 1)
                          (on-open {:send  (fn [fs] (locking ws (run! #(.join (.sendText ws % true)) fs)))
                                    :close #(.sendClose ws WebSocket/NORMAL_CLOSURE "")}))
                        (onText [_ ws data last?]
                          (.append buf data)
                          (when last?
                            (let [text (str buf)]
                              (.setLength buf 0)
                              (on-text text)))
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
         (set! (.-onopen ws) (fn [_] (on-open {:send #(run! (fn [f] (.send ws f)) %) :close #(.close ws)})))
         (set! (.-onmessage ws) (fn [e] (on-text (.-data e))))
         (set! (.-onclose ws) (fn [_] (close!)))))))

(defprotocol SocketClient
  "The WebSocket side of a connection made by `connect`."
  (open? [c]
    "Whether the connection's socket is open.")
  (client-id [c]
    "The connection's client id.")
  (reconnect! [c]
    "Close the socket and open a new one, e.g. after a login, logout or
     role change: the server builds the client's data tree from the upgrade
     request, so a new one carries the new session. Resuming then drops
     what the new tree no longer shows.")
  (close! [c]
    "Close the connection for good: no more reconnecting."))

(defn connect
  "A `sync.connection` over a WebSocket to `url` (`ws://` or `wss://`).
   Options: those of `conn/connect` except `:send` (`:replica`, `:delta`,
   `:store`, `:on-store-error`, `:resolve`), and:
   - `:client-id`  — this client's id (default a random UUID); keep it
                     across restarts, with the store, to resume after one
   - `:retry-ms`   — `[first max]` reconnect delays, doubling (default
                     `[500 30000]`)
   - `:on-status`  — fn called with `:open` or `:closed`
   - `:on-restore` — with a `:store`, called with `restore!`'s result
                     before the socket opens: attach listeners here
   - `:handlers`   — `sync.edn` handlers, the same as the server's; also
                     used for resume digests
   - `:encode`/`:decode` — message <-> string (default EDN with
                     `:handlers`)
   - `:chunk-size`, `:max-message-size` — as for the server's `start`

   Sending a message that cannot be encoded (e.g. a value with no handler)
   throws to the caller, e.g. of `change!`.

   Returns a `conn/Connection` and a `SocketClient`. Use `close!` to stop
   it, `reconnect!` after the session changed."
  [url {:keys [client-id retry-ms on-status on-restore handlers encode decode chunk-size max-message-size]
        :or   {retry-ms [500 30000] on-status (fn [_]) on-restore (fn [_])
               chunk-size default-chunk-size max-message-size default-max-message-size}
        :as   opts}]
  (let [encode         (or encode #(write-edn % handlers))
        decode         (or decode #(read-edn % handlers))
        client-id      (or client-id (str (random-uuid)))
        url            (with-client-id url client-id)
        [first-ms max-ms] retry-ms
        ;; the transport's state, held here only
        socket         (atom nil)   ; {:send :close} while open
        stopped        (atom false)
        delay-ms       (atom first-ms)
        frame-id       (atom 0)
        chunks         (atom nil)
        c              (conn/connect
                        (assoc (select-keys opts [:replica :delta :store :on-store-error :handlers :resolve])
                               :send (fn [msg]
                                       ;; encoded even when closed, so that a
                                       ;; value with no handler always throws
                                       (let [text (encode msg)]
                                         (when-let [{:keys [send]} @socket]
                                           (send (frames text (swap! frame-id inc) chunk-size)))))))
        close-socket!  #(when-let [{:keys [close]} @socket] (close))]
    (letfn [(open! []
              (open-socket url
                           {:on-open  (fn [s]
                                        (if @stopped
                                          ((:close s))
                                          (do (reset! socket s)
                                              (reset! delay-ms first-ms)
                                              (on-status :open)
                                              (conn/resubscribe! c (fn [_])))))
                           :on-text  (fn [frame]
                                       (let [[state text] (reassemble @chunks frame max-message-size)]
                                         (reset! chunks state)
                                         (when (string? text)
                                           (conn/receive! c (decode text)))))
                           :on-close (fn []
                                       (reset! chunks nil)
                                       (let [was-open (some? @socket)]
                                         (reset! socket nil)
                                         (when was-open (on-status :closed)))
                                       (when-not @stopped
                                         (let [ms @delay-ms]
                                           (swap! delay-ms #(min max-ms (* 2 %)))
                                           (after-ms ms open!))))}))]
      (if (:store opts)
        (conn/restore! c (fn [r] (on-restore r) (open!)))
        (open!)))
    (reify
      conn/Connection
      (view [_ id] (conn/view c id))
      (data [_ id] (conn/data c id))
      (subscribe! [_ id pattern listener cb] (conn/subscribe! c id pattern listener cb))
      (subscribe! [_ id pattern opts listener cb] (conn/subscribe! c id pattern opts listener cb))
      (listen! [_ id listener] (conn/listen! c id listener))
      (restore! [_ cb] (conn/restore! c cb))
      (unsubscribe! [_ id cb] (conn/unsubscribe! c id cb))
      (change! [_ id f cb] (conn/change! c id f cb))
      (change! [_ id f opts cb] (conn/change! c id f opts cb))
      (resubscribe! [_ cb] (conn/resubscribe! c cb))
      (receive! [_ msg] (conn/receive! c msg))

      SocketClient
      (open? [_] (some? @socket))
      (client-id [_] client-id)
      (reconnect! [_] (close-socket!))
      (close! [_]
        (reset! stopped true)
        (close-socket!)))))
