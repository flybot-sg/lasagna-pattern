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
   parameter, scoped to its Ring session (see `default-client-id`).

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

   One EDN text frame per message, the same on both sides. Patterns, symbols,
   sets, `#uuid` and `#inst` travel as they are; values EDN cannot print
   (e.g. `java.time` objects, regexes) cannot. Pass `:encode` and `:decode`
   to both sides to use another format."
  (:require
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.connection :as conn]
   #?(:clj [sg.flybot.pullable.sync.server :as server])
   #?(:clj [clojure.edn :as edn]
      :cljs [cljs.reader :as reader])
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
  "A message as an EDN string."
  [msg]
  (binding [*print-length* nil
            *print-level*  nil
            *print-meta*   false]
    (pr-str msg)))

(defn read-edn
  "A message from an EDN string."
  [s]
  #?(:clj  (edn/read-string s)
     :cljs (reader/read-string s)))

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
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (defn default-client-id
     "The client's id: the `client` query parameter, scoped to the Ring
      session key when there is one, so a client cannot take over another
      session's subscriptions by guessing its id. Nil without a `client`
      parameter."
     [request]
     (when-let [client (some-> (:query-string request) codec/form-decode (as-> p (when (map? p) (get p "client"))))]
       (if-let [session (:session/key request)]
         (str session "/" client)
         client))))

#?(:clj
   (defn- send-text!
     "Send `text` on `socket`; false when the socket is gone. Sends are
      serialised per socket, since adapters do not allow concurrent sends."
     [socket text]
     (try
       (locking socket (ws/send socket text))
       true
       (catch Exception _ false))))

#?(:clj
   (defn- own? [cid id]
     (and (vector? id) (= 2 (count id)) (= cid (first id)))))

#?(:clj
   (defn start
     "A `sync.server` that serves WebSocket clients. Options:
      - `:registry`  — a `sync/registry` (required)
      - `:data`      — fn of the Ring upgrade request returning the client's
                       data tree, e.g. its role tree (required). Called on
                       every run of the client's subscriptions; if it
                       throws, the client sees nothing.
      - `:accept`    — as for `server/start`
      - `:client-id` — fn of the upgrade request returning the client's id
                       (default `default-client-id`)
      - `:encode`/`:decode` — message <-> string (default EDN)

      Subscription ids in the registry are `[client-id sub]`."
     [{:keys [registry data accept client-id encode decode]
       :or   {client-id default-client-id encode write-edn decode read-edn}}]
     (assert (fn? data) "start needs a :data function of the request")
     (let [clients (atom {}) ; client-id -> {:socket :request}
           send    (fn [{id :sub :as msg}]
                     (when (and (vector? id) (= 2 (count id)))
                       (when-let [socket (get-in @clients [(first id) :socket])]
                         (send-text! socket (encode (assoc msg :sub (second id)))))))]
       (assoc (server/start (cond-> {:registry registry :send send}
                              accept (assoc :accept accept)))
              ::clients clients
              ::data data
              ::client-id client-id
              ::encode encode
              ::decode decode))))

#?(:clj
   (defn clients
     "Connected clients: `{client-id upgrade-request}`."
     [srv]
     (update-vals @(::clients srv) :request)))

#?(:clj
   (defn- attach! [srv cid socket request]
     (let [[old _] (swap-vals! (::clients srv) assoc cid {:socket socket :request request})]
       ;; the same client on a new socket: the old one is done
       (when-let [prev (get-in old [cid :socket])]
         (when-not (identical? prev socket)
           (try (ws/close prev 1000 "Replaced by a new connection") (catch Exception _)))))))

#?(:clj
   (defn- closed! [srv cid socket]
     (let [[old _] (swap-vals! (::clients srv)
                               (fn [m] (if (identical? socket (get-in m [cid :socket])) (dissoc m cid) m)))]
       (when (identical? socket (get-in old [cid :socket]))
         (server/detach! srv (filter #(own? cid %) (sync/subscriptions (server/registry srv))))))))

#?(:clj
   (defn- data-thunk
     "The subscriber's data for sync: a no-arg fn rebuilding the tree from
      the upgrade request on every run. A tree that fails to build is nil,
      which shows nothing."
     [srv cid request]
     (let [data (::data srv)]
       (fn []
         (try (data request)
              (catch Exception _ nil))))))

#?(:clj
   (defn- bad-message [srv socket sub message]
     (send-text! socket ((::encode srv) {:type :error :sub sub
                                         :error {:type :bad-message :message message}}))))

#?(:clj
   (defn- on-message [srv cid request socket text]
     (let [msg (try ((::decode srv) (str text)) (catch Exception _ ::unreadable))]
       (if-not (and (map? msg) (keyword? (:type msg)))
         (bad-message srv socket (when (map? msg) (:sub msg)) "Not a sync message")
         (try
           (server/receive! srv
                            (assoc msg :sub [cid (:sub msg)])
                            (cond-> {}
                              (= :subscribe (:type msg)) (assoc :data (data-thunk srv cid request))))
           (catch Exception e
             (bad-message srv socket (:sub msg) (or (ex-message e) (str e)))))))))

#?(:clj
   (defn handler
     "A Ring handler (sync and async arities) upgrading requests to sync
      WebSockets. Answers 400 to a request that is not a WebSocket upgrade or
      has no client id."
     [srv]
     (letfn [(respond [request]
               (let [cid (when (ws/upgrade-request? request) ((::client-id srv) request))]
                 (if-not cid
                   {:status  400
                    :headers {"Content-Type" "text/plain"}
                    :body    "Expected a WebSocket upgrade with a client id"}
                   {:ring.websocket/listener
                    {:on-open    (fn [socket] (attach! srv cid socket request))
                     :on-message (fn [socket text] (on-message srv cid request socket text))
                     :on-close   (fn [socket _ _] (closed! srv cid socket))
                     :on-error   (fn [socket _] (closed! srv cid socket))}})))]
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
      the sockets of sessions whose access shrinks, or resync on reconnect."
     ([srv pred]
      (resync! srv pred {}))
     ([srv pred {:keys [data]}]
      (let [cs  @(::clients srv)
            hit (set (for [[cid {:keys [request]}] cs :when (pred cid request)] cid))]
        (server/resync! srv
                        (fn [id] (and (vector? id) (contains? hit (first id))))
                        (if data
                          {:data (fn [[cid _]] (data cid (get-in cs [cid :request])))}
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
    (-send [_ m] (swap! sent conj (read-edn (str m))))
    (-ping [_ _]) (-pong [_ _])
    (-close [_ _ _] (reset! sent ::closed)))
  (defn socket [] (->FakeSocket (atom [])))
  (def db (atom {:n 1}))
  (def srv (start {:registry (sync/registry) :data (fn [req] {:n (:n @db) :who (:who req)})}))
  (def h (handler srv))
  (defn upgrade [cid] {:headers {"connection" "Upgrade" "upgrade" "websocket"}
                       :query-string (str "client=" cid) :who cid})
  (def listener (fn [cid] (:ring.websocket/listener (h (upgrade cid)))))

  ;; not an upgrade, or no client id: 400
  (:status (h {:headers {}})) ;=> 400
  (:status (h (assoc (upgrade "a") :query-string ""))) ;=> 400

  ;; two clients use the same subscription id, each with its own data
  (def a (socket))
  (def b (socket))
  (def la (listener "a"))
  (def lb (listener "b"))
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
  ((:on-open (listener "a")) a2)
  @(:sent a) ;=> ::closed
  ;; the old socket closing then does not detach the new one's subscriptions
  ((:on-close la) a 1000 "")
  (get-in (server/registry srv) [::sync/subs ["a" :mine] :detached-at]) ;=> nil

  ;; the current socket closing detaches them, so the client can resume
  ((:on-close lb) b 1000 "")
  (number? (get-in (server/registry srv) [::sync/subs ["b" :mine] :detached-at])) ;=> true
  (keys (clients srv)) ;=> ["a"]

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
  "Open a WebSocket to `url`. Calls `on-open` with a send fn and a close
   fn, `on-text` with every text message, and `on-close` once, when it
   closes or fails to open."
  [url {:keys [on-open on-text on-close]}]
  (let [closed (atom false)
        close! #(when (compare-and-set! closed false true) (on-close))]
    #?(:clj
       (let [buf      (StringBuilder.)
             listener (reify WebSocket$Listener
                        (onOpen [_ ws]
                          (.request ws 1)
                          (on-open {:send  (fn [text] (locking ws (.join (.sendText ws text true))))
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
         (set! (.-onopen ws) (fn [_] (on-open {:send #(.send ws %) :close #(.close ws)})))
         (set! (.-onmessage ws) (fn [e] (on-text (.-data e))))
         (set! (.-onclose ws) (fn [_] (close!)))))))

(defn connect
  "A `sync.connection` over a WebSocket to `url` (`ws://` or `wss://`).
   Options: those of `conn/connect` except `:send` (`:replica`, `:delta`,
   `:store`, `:on-store-error`), and:
   - `:client-id`  — this client's id (default a random UUID); keep it
                     across restarts, with the store, to resume after one
   - `:retry-ms`   — `[first max]` reconnect delays, doubling (default
                     `[500 30000]`)
   - `:on-status`  — fn called with `:open` or `:closed`
   - `:on-restore` — with a `:store`, called with `restore!`'s result
                     before the socket opens: attach listeners here
   - `:encode`/`:decode` — message <-> string (default EDN)

   Use `close!` to stop it."
  [url {:keys [client-id retry-ms on-status on-restore encode decode]
        :or   {retry-ms [500 30000] on-status (fn [_]) on-restore (fn [_])
               encode write-edn decode read-edn}
        :as   opts}]
  (let [client-id      (or client-id (str (random-uuid)))
        url            (with-client-id url client-id)
        [first-ms max-ms] retry-ms
        socket         (atom nil)   ; {:send :close} while open
        stopped        (atom false)
        delay-ms       (atom first-ms)
        c              (conn/connect
                        (assoc (select-keys opts [:replica :delta :store :on-store-error])
                               :send (fn [msg]
                                       (when-let [{:keys [send]} @socket]
                                         (try (send (encode msg)) (catch #?(:clj Exception :cljs :default) _))))))
        c              (assoc c ::socket socket ::stopped stopped ::client-id client-id)]
    (letfn [(open! []
              (open-socket url
                           {:on-open  (fn [s]
                                        (if @stopped
                                          ((:close s))
                                          (do (reset! socket s)
                                              (reset! delay-ms first-ms)
                                              (on-status :open)
                                              (conn/resubscribe! c (fn [_])))))
                           :on-text  (fn [text]
                                       (when-let [msg (try (decode text) (catch #?(:clj Exception :cljs :default) _ nil))]
                                         (conn/receive! c msg)))
                           :on-close (fn []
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
    c))

(defn open?
  "Whether the connection's socket is open."
  [c]
  (some? @(::socket c)))

(defn client-id
  "The connection's client id."
  [c]
  (::client-id c))

(defn close!
  "Close the connection for good: no more reconnecting."
  [c]
  (reset! (::stopped c) true)
  (when-let [{:keys [close]} @(::socket c)]
    (close)))
