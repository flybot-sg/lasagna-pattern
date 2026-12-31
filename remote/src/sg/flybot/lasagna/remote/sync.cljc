(ns sg.flybot.lasagna.remote.sync
  "`lasagna-sync` between processes. Optional: needs `sg.flybot/lasagna-sync`
   on the classpath.

   This namespace knows no transport and no wire format; they plug in:
   - transport: `remote.sync.transport` (the protocols), `remote.sync.ws`
     (WebSocket) and `remote.sync.sse` (Server-Sent Events and POSTs)
   - wire format: `remote.format` (transit+json by default, EDN,
     transit+msgpack; CBOR in `remote.format.cbor`), negotiated by the
     transport for each connection
   - framing: `remote.sync.chunk`, used by a transport

   ## Server (CLJ)

   ```clojure
   (require '[sg.flybot.lasagna.remote.sync :as remote-sync]
            '[sg.flybot.lasagna.remote.sync.ws :as ws]
            '[sg.flybot.lasagna.sync.server :as server])

   (def srv (remote-sync/start
             {:registry (sync/registry {:replica ... :source ...})
              :accept   (fn [proposal cb] ... (cb {:result :ok}))
              :data     (fn [request] (role-tree (:session request)))}))

   (def app (ws/wrap-sync my-handler srv {:path \"/sync\"}))
   ;; or over Server-Sent Events: (sse/wrap-sync my-handler srv {:path \"/sync\"})

   ;; srv is a sync.server: notify!, expire! and the rest work on it
   (server/notify! srv {:changes [['?_ :posts {:post/id 1}]]})
   ```

   Each client names its own subscriptions. The server keeps them as
   `[client-id sub]`, so two clients can both use `:mine`, and a client can
   only address its own. The transport derives a client's id from its
   request (see `default-client-id`); tying it to authenticated state is a
   requirement on you.

   When a client's channel closes, its subscriptions are detached: they
   keep recording history so a reconnecting client resumes from the
   version it holds. Call `server/expire!` periodically to drop the ones
   that never come back.

   ## Client (CLJ and CLJS)

   ```clojure
   (def c (remote-sync/connect (ws/transport \"wss://example.com/sync\")
                               {:replica (lww/replica {...})}))
   ;; c is a sync.connection: subscribe!, change! and the rest work on it
   (conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
                    render! (fn [_]))
   ```

   The connection reconnects with backoff and, each time it opens, calls
   `resubscribe!`: subscriptions resume from the version they hold and
   pending changes are resent. Messages sent while it is closed are dropped;
   `resubscribe!` covers them."
  (:require [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync.transport :as transport]
            #?@(:clj [[sg.flybot.lasagna.sync.server :as server]
                      [ring.util.codec :as ring-codec]
                      [sg.flybot.lasagna.sync.subscription :as subscription]]))
  #?(:clj (:import [java.util.concurrent CompletableFuture TimeUnit])))

;;=============================================================================
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (defn default-client-id
     "The client's id: the `client` query parameter, scoped to the Ring
      session key when there is one. Nil without a `client` parameter.

      The client id must be tied to authenticated state: whoever connects
      with a client's id takes over its channel, receives its pushes
      (computed with its tree) and can send changes as it. Without a Ring
      session (`wrap-session` before the handler), the id is only what the
      client sent; then give the transport a `:client-id` fn deriving it
      from your authentication, e.g. `(str user-id \"/\" client-param)`."
     [request]
     (when-let [client (some-> (:query-string request) ring-codec/form-decode (as-> p (when (map? p) (get p "client"))))]
       (if-let [session (:session/key request)]
         (str session "/" client)
         client))))

#?(:clj
   (defn- own? [cid id]
     (and (vector? id) (= 2 (count id)) (= cid (first id)))))

(defn- formats-of
  "`formats`, or the defaults with `handlers`; throws for an empty one."
  [who formats handlers]
  (when (and (some? formats) (empty? formats))
    (throw (ex-info (str who " needs at least one format in :formats") {:formats formats})))
  (vec (or formats (format/formats {:handlers handlers}))))

#?(:clj
     (defn- answerable
       "`accept`, throwing in its place an exception that whoever handles the
      message can answer: its cause is what `accept` threw, and `::refuse!`
      in its data is a fn rejecting the change, unless `accept` had
      answered it. Where the answer itself could not be given (`cb` threw),
      the exception is thrown as it is: the client has to connect and ask
      again."
       [accept]
       (fn [proposal cb]
         (let [answer (atom nil)] ; nil, :given or :failed
           (try (accept proposal
                        (fn [r]
                          (reset! answer :given)
                          (try (cb r)
                               (catch Throwable e
                                 (reset! answer :failed)
                                 (throw e)))))
                (catch Throwable e
                  (throw (if (= :failed @answer)
                           e
                           (ex-info
                             ":accept threw"
                             {::refuse!
                                (fn []
                                  (when-not @answer
                                    (cb {:error {:type :accept
                                                 :message
                                                   "Internal server error"}})))}
                             e)))))))))

#?(:clj
     (defn- as-thrown
       "Call `f`, for a caller in process: what an `answerable` accept threw
      is thrown as it was."
       [f]
       (try (f)
            (catch clojure.lang.ExceptionInfo e
              (throw (if (::refuse! (ex-data e)) (ex-cause e) e))))))

#?(:clj
     (defn- encode-errors
       "The `:encode` errors for a client whose message for its subscription
      `sub` could not be encoded, in the order to try them: one with `sub`
      as it is and, as `sub` itself may be what the format cannot carry, one
      whose `:sub` is `{::unencodable text}`, `text` being `sub` as printed.
      That is no subscription's id, so no other one takes the error for its
      own."
       {:examples
          {[:mine] [{:type :error
                     :sub :mine
                     :error {:type :encode :message "Internal server error"}}
                    {:type :error
                     :sub {::unencodable ":mine"}
                     :error {:type :encode :message "Internal server error"}}]
           [nil] [{:type :error
                   :sub nil
                   :error {:type :encode :message "Internal server error"}}
                  {:type :error
                   :sub {::unencodable "nil"}
                   :error {:type :encode :message "Internal server error"}}]
           [(keyword "a\rb")]
             [{:type :error
               :sub (keyword "a\rb")
               :error {:type :encode :message "Internal server error"}}
              {:type :error
               :sub {::unencodable ":a\rb"}
               :error {:type :encode :message "Internal server error"}}]}}
       [sub]
       (mapv (fn [s]
               {:type :error
                :sub s
                :error {:type :encode :message "Internal server error"}})
         [sub {::unencodable (pr-str sub)}])))

#?(:clj (defn- send-failure
          "Send `msg` on channel `ch`. Nil, or the exception it threw."
          [ch msg]
          (try (transport/send! ch msg) nil (catch Exception e e))))

(defprotocol Clients
  "The connected clients of a server made by `start`."
  (clients [srv]
    "Connected clients: `{client-id request}`.")
  (disconnect! [srv client-id]
    "Close the client's channel, e.g. when its session ends. Its
     subscriptions are detached, and the client reconnects (with a new
     request) unless it was closed for good."))

#?(:clj
     (defn start
       "A sync server for remote clients. It is:
      - a `server/Server`: `server/notify!`, `server/expire!` and the rest
        work on it
      - a `Clients`: `clients`, `disconnect!`
      - a `transport/Hub`, for a transport to serve it, e.g.
        `remote.sync.ws/wrap-sync`

      Options:
      - `:registry` — a `sync/registry` (required)
      - `:data`     — fn of the client's request returning its data tree,
                      e.g. its role tree (required). Called on every run of
                      the client's subscriptions, with the request of its
                      newest connection: from the moment that opens, it
                      serves those detached from an earlier one too, also
                      before the client subscribes again, and in place of
                      a tree given to them earlier with `resync!`. Nil
                      shows nothing. If it
                      throws, the tree is unavailable: the client is sent
                      none of its data and keeps what it holds, and its
                      subscription and changes are answered `:unavailable`
                      and sent again until the tree builds (see `sync`).
      - `:on-error` — fn of `[exception request]`, called when `:data`
                      throws, `:accept` throws (any `Throwable`) on a
                      client's change, or a message to the client cannot be
                      encoded, e.g. to log it (default: a warning on stderr
                      for the last two, as the registry reports `:data`). It
                      may be called more than once for one failure of
                      `:data`: the tree is built inside a `swap!`, which can
                      retry.
      - `:accept`   — as for `server/start`, but when it throws on a change
                      that came through a transport, the exception goes to
                      `:on-error` and not to the transport, and the client
                      is answered with a `:reject` whose `:error` has the
                      `:type` `:accept` and does not say what it was: the
                      change is rolled back and not sent again. If it had
                      called `cb` before it threw, that answer stands. A
                      caller of `server/receive!` gets the exception.
      - `:formats`  — the `remote.format/Format`s it speaks, preferred
                      first; each client's transport settles on one of them
                      (default `format/formats` with `:handlers`)
      - `:handlers` — handlers for the default formats (see
                      `remote.format`); the same as the clients' and the
                      registry's

      A message to a client that cannot be encoded in its format goes to
      `:on-error`, and the client gets an `:error` of `:type` `:encode` in
      its place. Its `:sub` is the subscription's id or, where the format
      cannot carry the id itself, `{::unencodable text}` with the id as
      printed. Nothing is thrown to the caller of `server/notify!`,
      `resync!` or `transport/received!`, and every other subscription and
      client still gets its messages.

      Subscription ids in the registry are `[client-id sub]`."
       [{:keys [registry data accept formats handlers on-error]}]
       (assert (fn? data) "start needs a :data function of the request")
       (let [formats (formats-of "start" formats handlers)
             ;; client-id -> {:channel :request}, held here only: `:open`, the
             ;; connected clients; `:lost`, the last connection of those that
             ;; are not, while they have subscriptions
             conns (atom {:open {} :lost {}})
             open #(get-in @conns [:open %])
             ;; without :on-error, a warning saying `what` happened; nil when
             ;; another reports it
             report (fn [e request what]
                      (cond on-error (try (on-error e request)
                                          (catch Exception _ nil))
                            what (binding [*out* *err*]
                                   (println (str "remote.sync: "
                                                 what
                                                 ", give :on-error to log it -")
                                            (ex-message e)))))
             ;; whose subscription `id` is; nil when it is no client's
             client-of (fn [id]
                         (when (and (vector? id) (= 2 (count id))) (first id)))
             ;; send `msg`, with the client's own id, to a connected client.
             ;; One that cannot be encoded, e.g. for a value with no handler,
             ;; is reported and the client hears of it: nothing else fails
             tell! (fn [{ch :channel request :request} msg]
                     (when-let [e (send-failure ch msg)]
                       (report e request "a message cannot be encoded")
                       ;; the first that goes
                       (some #(nil? (send-failure ch %))
                             (encode-errors (:sub msg)))))
             send (fn [{id :sub :as msg}]
                    (when-let [conn (open (client-of id))]
                      (tell! conn (assoc msg :sub (second id)))))
             inner (server/start (cond-> {:registry registry :send send}
                                   accept (assoc :accept (answerable accept))))
             ;; the subscriber's data: rebuilt from the request on every run.
             ;; A tree that fails to build is reported, then left to sync,
             ;; which takes it as unavailable: never as one showing nothing,
             ;; which would wipe the client and refuse its changes (#51)
             build (fn [request]
                     (try (data request)
                          (catch Exception e (report e request nil) (throw e))))
             latest (fn [cid]
                      (let [{:keys [open lost]} @conns]
                        (or (get open cid) (get lost cid))))
             ;; a subscription's `:data`: `tree`, or what it returns when a
             ;; fn, while `conn` is its client's latest connection; from then
             ;; on, the tree of the latest one's request
             while-on (fn [conn cid tree]
                        (fn []
                          (let [now (or (latest cid) conn)]
                            (cond (not (identical? conn now)) (build (:request
                                                                       now))
                                  (fn? tree) (tree)
                                  :else tree))))
             ;; `(tree-of id)`, given in process to subscription `id`
             given (fn [id tree-of]
                     (if-let [cid (client-of id)]
                       (let [conn (latest cid)]
                         (while-on conn cid (tree-of id)))
                       (tree-of id)))
             ;; drop the lost connections that no subscription needs
             forget! (fn []
                       (swap! conns (fn [m]
                                      (update m
                                              :lost
                                              select-keys
                                              (map client-of
                                                (subscription/subscriptions
                                                  (server/registry inner)))))))]
         (reify
           server/Server
             (registry [_] (server/registry inner))
             (receive! [_ msg] (as-thrown #(server/receive! inner msg)))
             (receive! [_ msg opts]
               (as-thrown #(server/receive! inner
                                            msg
                                            (cond-> opts
                                              (contains? opts :data)
                                                (update :data
                                                        (fn [tree]
                                                          (given (:sub msg)
                                                                 (constantly
                                                                   tree))))))))
             (resync! [_ pred] (server/resync! inner pred))
             (resync! [_ pred opts]
               (server/resync! inner
                               pred
                               (cond-> opts
                                 (contains? opts :data)
                                   (update :data
                                           (fn [tree]
                                             (let [tree-of (if (fn? tree)
                                                             tree
                                                             (constantly tree))]
                                               #(given % tree-of)))))))
             (detach! [_ ids] (server/detach! inner ids))
             (expire! [_ ttl]
               (let [r (server/expire! inner ttl)]
                 (forget!)
                 r))
             (notify! [_] (server/notify! inner))
             (notify! [_ opts] (server/notify! inner opts))
           Clients
             (clients [_] (update-vals (:open @conns) :request))
             (disconnect! [_ cid]
               (some-> (:channel (open cid))
                       (transport/close! "Disconnected by the server")))
           transport/Hub
             (formats [_] formats)
             (opened! [_ cid request ch]
               (let [[old _] (swap-vals! conns
                                         (fn [m]
                                           (-> m
                                               (assoc-in [:open cid]
                                                         {:channel ch
                                                          :request request})
                                               (update :lost dissoc cid))))]
                 ;; the same client on a new channel: the old one is done
                 (when-let [prev (get-in old [:open cid :channel])]
                   (when (not= prev ch)
                     (transport/close! prev "Replaced by a new connection")))))
             (received! [_ cid msg]
               (if-let [{request :request :as conn} (open cid)]
                 ;; untrusted: what did not decode, or is not a message, is refused
                 (do (if-not (and (map? msg) (keyword? (:type msg)))
                       (tell! conn
                              {:type :error
                               :sub (when (map? msg) (:sub msg))
                               :error {:type :bad-message
                                       :message "Not a sync message"}})
                       ;; malformed fields are refused by sync's own message check
                       (try (server/receive!
                              inner
                              (assoc msg :sub [cid (:sub msg)])
                              (cond-> {}
                                (= :subscribe (:type msg))
                                  (assoc :data
                                    (while-on conn cid #(build request)))))
                            (catch clojure.lang.ExceptionInfo e
                              (let [refuse! (::refuse! (ex-data e))]
                                (when-not refuse! (throw e))
                                ;; the client is answered whatever :on-error does
                                (try
                                  (report (ex-cause e) request ":accept threw")
                                  (catch Throwable _ nil))
                                (refuse!)))))
                     true)
                 false))
             (closed! [_ cid ch]
               (let [[old _] (swap-vals! conns
                                         (fn [m]
                                           (let [conn (get-in m [:open cid])]
                                             (if (and conn
                                                      (= ch (:channel conn)))
                                               (-> m
                                                   (update :open dissoc cid)
                                                   (assoc-in [:lost cid] conn))
                                               m))))]
                 (when (= ch (get-in old [:open cid :channel]))
                   (server/detach! inner
                                   (filter #(own? cid %)
                                     (subscription/subscriptions
                                       (server/registry inner))))
                   (forget!))))))))

#?(:clj
     (defn resync!
       "Send fresh snapshots to every subscription of the connected clients
      for which `(pred client-id request)` is true, e.g. those of a session
      whose role changed; see `sync/resync-where`. With `:data`, a fn of
      `[client-id request]`, each one's data becomes its result, until the
      client opens a new connection; otherwise the server's `:data` fn keeps
      rebuilding it.

      A client that is not connected is not resynced: connecting again gives
      it its new data tree but, if it resumes, it keeps what it holds. Close
      the channels of sessions whose access shrinks (`disconnect!`), or
      resync on reconnect."
       ([srv pred] (resync! srv pred {}))
       ([srv pred {:keys [data]}]
        (let [cs (clients srv)
              hit (set (for [[cid request] cs :when (pred cid request)] cid))]
          (server/resync!
            srv
            (fn [id] (and (vector? id) (contains? hit (first id))))
            (if data {:data (fn [[cid _]] (data cid (get cs cid)))} {}))))))

;;=============================================================================
;; Client (CLJ and CLJS)
;;=============================================================================

(defn- after-ms [ms f]
  #?(:clj  (.execute (CompletableFuture/delayedExecutor ms TimeUnit/MILLISECONDS) f)
     :cljs (js/setTimeout f ms)))

(defprotocol Client
  "The transport side of a connection made by `connect`."
  (open? [c]
    "Whether the connection's channel is open.")
  (client-id [c]
    "The connection's client id.")
  (reconnect! [c]
    "Close the channel and open a new one, e.g. after a login, logout or
     role change: the server builds the client's data tree from the
     connection's request, so a new one carries the new session. Resuming
     then drops what the new tree no longer shows.")
  (close! [c]
    "Close the connection for good: no more reconnecting."))

(defn connect
  "A `sync.connection` over `transport`, a `transport/Transport`, e.g.
   `(remote.sync.ws/transport url)`. Options: those of `conn/connect` except
   `:send` (`:replica`, `:delta`, `:store`, `:on-store-error`, `:resolve`),
   and:
   - `:client-id`  — this client's id (default a random UUID); keep it
                     across restarts, with the store, to resume after one
   - `:retry-ms`   — `[first max]` reconnect delays, doubling (default
                     `[500 30000]`)
   - `:on-status`  — fn called with `:open` or `:closed`
   - `:on-restore` — with a `:store`, called with `restore!`'s result
                     before the channel opens: attach listeners here
   - `:formats`    — the `remote.format/Format`s to offer, preferred
                     first; the transport settles on one the server has
                     (default `format/formats` with `:handlers`: transit+json
                     first). While closed, a message is checked against the
                     format last used, or before any against each of them.
   - `:handlers`   — handlers, the same as the server's (see
                     `remote.format`); used by the default formats and for
                     resume digests

   Sending a message that cannot be encoded (e.g. a value with no handler)
   throws to the caller, e.g. of `change!`.

   Returns a `conn/Connection` and a `Client`. Use `close!` to stop it,
   `reconnect!` after the session changed."
  [transport {:keys [client-id retry-ms on-status on-restore handlers formats]
              :or   {retry-ms [500 30000] on-status (fn [_]) on-restore (fn [_])}
              :as   opts}]
  (let [formats        (formats-of "connect" formats handlers)
        client-id      (or client-id (str (random-uuid)))
        [first-ms max-ms] retry-ms
        ;; the connection's state, held here only
        channel        (atom nil)   ; the channel while open
        last-format    (atom nil)   ; the format the last channel used
        stopped        (atom false)
        delay-ms       (atom first-ms)
        c              (conn/connect
                        (assoc (select-keys opts [:replica :delta :store :on-store-error :handlers :resolve])
                               :send (fn [msg]
                                       (if-let [ch @channel]
                                         (transport/send! ch msg)
                                         ;; encoded even when closed, so that a
                                         ;; value with no handler always throws:
                                         ;; in the format last used, or before
                                         ;; any, in each the transport may take
                                         (run! #(format/encode % msg)
                                               (if-let [f @last-format] [f] formats))))))
        close-channel! #(some-> @channel (transport/close! "Closed by the client"))]
    (letfn [(open! []
              (transport/open! transport client-id formats
                               {:on-open  (fn [ch]
                                            (if @stopped
                                              (transport/close! ch "Closed by the client")
                                              (do (reset! channel ch)
                                                  (reset! last-format (transport/wire-format ch))
                                                  (reset! delay-ms first-ms)
                                                  (on-status :open)
                                                  (conn/resubscribe! c (fn [_])))))
                                :on-message (fn [msg] (conn/receive! c msg))
                                :on-close (fn []
                                            (let [was-open (some? @channel)]
                                              (reset! channel nil)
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

      Client
      (open? [_] (some? @channel))
      (client-id [_] client-id)
      (reconnect! [_] (close-channel!))
      (close! [_]
        (reset! stopped true)
        (close-channel!)))))
