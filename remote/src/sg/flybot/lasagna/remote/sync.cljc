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
  (:require [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :as conn]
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

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync.server :as server])
  ;; client ids
  (default-client-id {:query-string "client=abc"}) ;=> "abc"
  (default-client-id {:query-string "client=abc" :session/key "s1"}) ;=> "s1/abc"
  (default-client-id {:query-string "other=1"}) ;=> nil
  (default-client-id {}) ;=> nil
  ;; a server with fake channels, as a transport would report them
  (defrecord FakeChannel [sent]
    transport/Channel
      (send! [_ msg] (swap! sent conj msg))
      (close! [_ _] (reset! sent ::closed))
      (wire-format [_] (format/edn)))
  (defn channel [] (->FakeChannel (atom [])))
  (def db (atom {:n 1}))
  (def srv
    (start {:registry (sync/registry)
            :data (fn [req] {:n (:n @db) :who (:who req)})}))
  (map format/id (transport/formats srv)) ;=> [:transit-json :edn :transit-msgpack]
  (defn say [cid msg] (transport/received! srv cid msg))
  ;; two clients use the same subscription id, each with its own data
  (def a (channel))
  (def b (channel))
  (transport/opened! srv "a" {:who "a"} a)
  (transport/opened! srv "b" {:who "b"} b)
  (say "a" {:type :subscribe :sub :mine :pattern '{:who ?w}})
  (say "b" {:type :subscribe :sub :mine :pattern '{:who ?w}})
  (map :result @(:sent a)) ;=> '[{w "a"}]
  (map :result @(:sent b)) ;=> '[{w "b"}]
  (subscription/subscriptions (server/registry srv)) ;=> #{["a" :mine] ["b" :mine]}
  (clients srv) ;=> {"a" {:who "a"} "b" {:who "b"}}
  ;; pushes reach the right channel, with the client's own id
  (say "a" {:type :subscribe :sub :n :pattern '{:n ?n}})
  (swap! db update :n inc)
  (server/notify! srv)
  (map (juxt :type :sub) @(:sent a)) ;=> [[:snapshot :mine] [:snapshot :n] [:push :n]]
  ;; a message that is not one gets an error, nothing else happens
  (transport/received! srv "b" ::transport/unreadable) ;=> true
  (-> @(:sent b)
      peek
      :error
      :type) ;=> :bad-message
  (transport/received! srv "b" {:no-type 1})
  (-> @(:sent b)
      peek
      :error
      :type) ;=> :bad-message
  ;; and a message from a client that is not connected is dropped
  (say "nobody" {:type :subscribe :sub :x :pattern '{:n ?n}}) ;=> false
  (contains? (subscription/subscriptions (server/registry srv)) ["nobody" :x]) ;=> false
  ;; the same client on a new channel replaces the old one
  (def a2 (channel))
  (transport/opened! srv "a" {:who "a"} a2)
  @(:sent a) ;=> ::closed
  ;; the old channel closing then does not detach the new one's subscriptions
  (transport/closed! srv "a" a)
  (get-in (server/registry srv) [::sync/subs ["a" :mine] :detached-at]) ;=> nil
  ;; the current channel closing detaches them, so the client can resume
  (transport/closed! srv "b" b)
  (number? (get-in (server/registry srv)
                   [::sync/subs ["b" :mine] :detached-at])) ;=> true
  (keys (clients srv)) ;=> ["a"]
  ;; resync! by client
  (reset! (:sent a2) [])
  (resync! srv (fn [cid _] (= "a" cid)))
  (map (juxt :type :sub) @(:sent a2)) ;=>> (fn [ms] (= #{[:snapshot :mine] [:snapshot :n]} (set ms)))
  ;; disconnect! closes the client's channel
  (disconnect! srv "a")
  @(:sent a2) ;=> ::closed
  ;; a tree that fails to build: reported, and unavailable to the client,
  ;; never an empty tree
  (def errors (atom []))
  (def flaky
    (start {:registry (sync/registry)
            :data (fn [req] (throw (ex-info "db down" {:who (:who req)})))
            :on-error (fn [e req]
                        (swap! errors conj [(ex-message e) (:who req)]))}))
  (def f (channel))
  (transport/opened! flaky "f" {:who "f"} f)
  (transport/received! flaky
                       "f"
                       {:type :subscribe :sub :mine :pattern '{:who ?w}})
  (-> @(:sent f)
      peek
      :error
      :type) ;=> :unavailable
  @errors ;=> [["db down" "f"]]
  ;; a message that cannot be encoded: the server gets the exception, and the
  ;; client an error that does not say what it was
  (for [hook [nil (fn [e req] (swap! errors conj [(ex-message e) (:who req)]))]
        :let [sent (atom [])
              out (java.io.StringWriter.)
              srv (start {:registry (sync/registry)
                          :data (constantly {:n 1})
                          :on-error hook})]]
    (binding [*err* out]
      (transport/opened! srv
                         "f"
                         {:who "f"}
                         (reify
                           transport/Channel
                             (send! [_ msg]
                               (if (:result msg)
                                 (throw (ex-info "no handler" {}))
                                 (swap! sent conj msg)))
                             (close! [_ _])
                             (wire-format [_] (format/edn))))
      (transport/received! srv
                           "f"
                           {:type :subscribe :sub :mine :pattern '{:n ?n}})
      [@sent (str out) (peek @errors)]))
  ;=>
  [[[{:type :error
      :sub :mine
      :error {:type :encode :message "Internal server error"}}]
    "remote.sync: a message cannot be encoded, give :on-error to log it - no handler\n"
    ["db down" "f"]]
   [[{:type :error
      :sub :mine
      :error {:type :encode :message "Internal server error"}}] ""
    ["no handler" "f"]]]
  ;; :formats must have one
  (start {:registry (sync/registry) :data (constantly {}) :formats []}) ;throws=>> #:error{:message #"at least one format"}
)

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {[:posts] :post/id}}))
           db (atom [{:post/id 1 :title :a}])
           q (atom [])
           cbs (atom nil)
           errors (atom [])
           srv (start {:registry (sync/registry {:replica (rep "server")
                                                 :source (fn [] {:posts @db})})
                       :data (fn [_] {:posts @db})
                       :on-error (fn [e _] (swap! errors conj (ex-message e)))
                       :accept (fn [_ _] (throw (ex-info "constraint" {})))})
           drain (fn []
                   (while (seq @q)
                     (let [f (first @q)]
                       (swap! q subvec 1)
                       (f))))
           c (connect (reify
                        transport/Transport
                          (open! [_ _ _ m] (reset! cbs m)))
                      {:replica (rep "c") :client-id "c"})]
       (transport/opened! srv
                          "c"
                          {}
                          (reify
                            transport/Channel
                              (send! [_ m]
                                (swap! q conj (fn [] ((:on-message @cbs) m))))
                              (close! [_ _])
                              (wire-format [_] (format/edn))))
       ((:on-open @cbs)
         (reify
           transport/Channel
             (send! [_ m]
               (swap! q conj
                 (fn []
                   (try (transport/received! srv "c" m)
                        (catch Throwable _ nil)))))
             (close! [_ _])
             (wire-format [_] (format/edn))))
       (drain)
       (conn/subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
       (drain)
       (conn/change! c
                     :s
                     (fn [t] (assoc-in t [:posts {:post/id 1} :title] :x))
                     (fn [_]))
       (drain)
       {:reported (vec (distinct @errors))})
     {:reported ["constraint"]})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {[:posts] :post/id}}))
           wait (fn [f]
                  (loop [n 250]
                    (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))
           db (atom [{:post/id 1 :title :a}])
           tried (atom 0)
           answers (atom [])
           subscribed (promise)
           srv (start {:registry (sync/registry {:replica (rep "server")
                                                 :source (fn [] {:posts @db})})
                       :data (fn [_] {:posts @db})
                       :accept (fn [_ _]
                                 (swap! tried inc)
                                 (throw (ex-info "constraint" {})))})
           j ((requiring-resolve 'ring.adapter.jetty/run-jetty)
               ((requiring-resolve 'sg.flybot.lasagna.remote.sync.sse/wrap-sync)
                 (fn [_] {:status 404})
                 srv
                 {:heartbeat-ms 100})
               {:port 0 :join? false})
           c (connect
               ((requiring-resolve 'sg.flybot.lasagna.remote.sync.sse/transport)
                 (str "http://localhost:" (.getPort (.getURI j)) "/sync"))
               {:replica (rep "c") :retry-ms [20 100]})]
       (try (wait (fn [] (open? c)))
            (conn/subscribe! c
                             :s
                             '{:posts ?all}
                             {:mode :replica}
                             (fn [_])
                             (fn [r] (deliver subscribed r)))
            (deref subscribed 5000 nil)
            (conn/change! c
                          :s
                          (fn [t] (assoc-in t [:posts {:post/id 1} :title] :x))
                          (fn [r] (swap! answers conj r)))
            (wait (fn [] (or (seq @answers) (>= @tried 3))))
            {:accept-asked-3-times-or-more (>= @tried 3)
             :client-was-answered (boolean (seq @answers))
             :server-has (mapv :title @db)}
            (finally (close! c) (.stop j))))
     {:accept-asked-3-times-or-more false
      :client-was-answered true
      :server-has [:a]})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {[:posts] :post/id}}))
           db (atom [{:post/id 1 :title :a}])
           q (atom [])
           cbs (atom nil)
           got (atom [])
           thrown (atom [])
           answers (atom [])
           srv (start {:registry (sync/registry {:replica (rep "server")
                                                 :source (fn [] {:posts @db})})
                       :data (fn [_] {:posts @db})
                       :on-error (fn [e _] (assert (instance? Exception e)) nil)
                       :accept (fn [_ _]
                                 (throw (AssertionError. "assertion failed")))})
           drain (fn []
                   (while (seq @q)
                     (let [f (first @q)]
                       (swap! q subvec 1)
                       (f))))
           c (connect (reify
                        transport/Transport
                          (open! [_ _ _ m] (reset! cbs m)))
                      {:replica (rep "c") :client-id "c"})]
       (transport/opened! srv
                          "c"
                          {}
                          (reify
                            transport/Channel
                              (send! [_ m]
                                (swap! got conj (:type m))
                                (swap! q conj (fn [] ((:on-message @cbs) m))))
                              (close! [_ _])
                              (wire-format [_] (format/edn))))
       ((:on-open @cbs)
         (reify
           transport/Channel
             (send! [_ m]
               (swap! q conj
                 (fn []
                   (try (transport/received! srv "c" m)
                        (catch Throwable e (swap! thrown conj :thrown))))))
             (close! [_ _])
             (wire-format [_] (format/edn))))
       (drain)
       (conn/subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
       (drain)
       (conn/change! c
                     :s
                     (fn [t] (assoc-in t [:posts {:post/id 1} :title] :x))
                     (fn [r] (swap! answers conj (some? (:error r)))))
       (drain)
       {:thrown @thrown :sent-to-client @got :answers @answers})
     {:thrown [] :sent-to-client [:snapshot :reject] :answers [true]})
  ;=> true
)

^:rct/test
(comment
  (= (let [chan (fn [a]
                  (reify
                    transport/Channel
                      (send! [_ m] (swap! a conj m))
                      (close! [_ _] nil)
                      (wire-format [_] (format/edn))))
           srv (start {:registry (sync/registry)
                       :data (fn [req] {:role (:role req)})})
           s1 (atom [])
           s2 (atom [])
           a (chan s1)
           b (chan s2)]
       (transport/opened! srv "u" {:role :admin} a)
       (transport/received! srv
                            "u"
                            {:type :subscribe :sub :s :pattern '{:role ?r}})
       (transport/closed! srv "u" a)
       (transport/opened! srv "u" {:role :member} b)
       (resync! srv (constantly true))
       (select-keys (peek @s2) [:type :sub :result]))
     '{:type :snapshot :sub :s :result {r :member}})
  ;=> true
  (= (let [chan (fn [a]
                  (reify
                    transport/Channel
                      (send! [_ m] (swap! a conj m))
                      (close! [_ _] nil)
                      (wire-format [_] (format/edn))))
           srv (start {:registry (sync/registry)
                       :data (fn [req] {:role (:role req)})})
           s1 (atom [])
           s2 (atom [])
           a (chan s1)
           b (chan s2)]
       (transport/opened! srv "u" {:role :admin} a)
       (transport/received! srv
                            "u"
                            {:type :subscribe :sub :s :pattern '{:role ?r}})
       (transport/opened! srv "u" {:role :member} b)
       (transport/closed! srv "u" a)
       (transport/received! srv "u" {:type :resync :sub :s})
       (select-keys (peek @s2) [:type :sub :result]))
     '{:type :snapshot :sub :s :result {r :member}})
  ;=> true
  (= (let [chan (fn [a]
                  (reify
                    transport/Channel
                      (send! [_ m] (swap! a conj m))
                      (close! [_ _] nil)
                      (wire-format [_] (format/edn))))
           srv (start {:registry (sync/registry)
                       :data (fn [req] {:role (:role req)})})
           a (chan (atom []))]
       (transport/opened! srv "u" {:role :admin} a)
       (transport/received! srv
                            "u"
                            {:type :subscribe :sub :s :pattern '{:role ?r}})
       (transport/closed! srv "u" a)
       (mapv (fn [role]
               (let [s (atom [])
                     ch (chan s)]
                 (transport/opened! srv "u" {:role role} ch)
                 (transport/received! srv "u" {:type :resync :sub :s})
                 (transport/closed! srv "u" ch)
                 (:result (peek @s))))
         [:member :guest :admin]))
     '[{r :member} {r :guest} {r :admin}])
  ;=> true
)

^:rct/test
(comment
  (= (let [v (let [cr (str (char 13))
                   bad (keyword (str "a" cr "b"))
                   errs (atom [])
                   sent (atom [])
                   f (format/edn)
                   srv (start {:registry (sync/registry)
                               :data (fn [_] {:n 1})
                               :on-error (fn [e _]
                                           (swap! errs conj (ex-message e)))})]
               (transport/opened! srv
                                  "a"
                                  {}
                                  (reify
                                    transport/Channel
                                      (send! [_ m]
                                        (if (.contains (str (format/encode f m))
                                                       cr)
                                          (throw (ex-info "carriage return" {}))
                                          (swap! sent conj m)))
                                      (close! [_ _] nil)
                                      (wire-format [_] f)))
               (let [r (try (transport/received!
                              srv
                              "a"
                              {:type :subscribe :sub bad :pattern '{:n ?n}})
                            (catch Exception e [:threw (ex-message e)]))]
                 {:subscribe r
                  :sent (count @sent)
                  :reported @errs
                  :subscription-kept (contains? (subscription/subscriptions
                                                  (server/registry srv))
                                                ["a" bad])}))]
       (boolean (and ((fn [v]
                        (and (true? (:subscribe v))
                             (pos? (:sent v))
                             (boolean (seq (:reported v)))))
                       v))))
     true)
  ;=> true
  (= (let [cr (str (char 13))
           bad (keyword (str "a" cr "b"))
           db (atom {:n 1})
           srv (start {:registry (sync/registry)
                       :data (fn [_] @db)
                       :on-error (fn [_ _] nil)})
           attempt
             (fn [f]
               (try (f) :returned (catch Exception e [:threw (ex-message e)])))
           open (fn [cid]
                  (let [a (atom [])
                        f (format/edn)]
                    (transport/opened!
                      srv
                      cid
                      {}
                      (reify
                        transport/Channel
                          (send! [_ m]
                            (if (.contains (str (format/encode f m)) cr)
                              (throw (ex-info "carriage return" {}))
                              (swap! a conj (:type m))))
                          (close! [_ _] nil)
                          (wire-format [_] f)))
                    a))
           boxes (mapv (fn [i] (open (str "c" i))) (range 20))]
       (dotimes [i 20]
         (attempt (fn []
                    (transport/received! srv
                                         (str "c" i)
                                         {:type :subscribe
                                          :sub (if (= i 7) bad :x)
                                          :pattern '{:n ?n}}))))
       (swap! db update :n inc)
       (let [n (attempt (fn [] (server/notify! srv)))]
         {:notify n
          :clients 20
          :with-a-good-id 19
          :got-the-push (count (filter (fn [b] (some #{:push} @b)) boxes))}))
     {:notify :returned :clients 20 :with-a-good-id 19 :got-the-push 19})
  ;=> true
  (= (let [id [:x (java.util.BitSet.)]
           db (atom {:n 1})
           errs (atom [])
           f (format/edn)
           srv (start {:registry (sync/registry)
                       :data (fn [_] @db)
                       :on-error (fn [e _] (swap! errs conj (ex-message e)))})
           attempt
             (fn [g]
               (try (g) :returned (catch Exception e [:threw (ex-message e)])))
           open (fn [cid]
                  (let [a (atom [])]
                    (transport/opened! srv
                                       cid
                                       {}
                                       (reify
                                         transport/Channel
                                           (send! [_ m]
                                             (format/encode f m)
                                             (swap! a conj
                                               [(:type m) (:type (:error m))]))
                                           (close! [_ _] nil)
                                           (wire-format [_] f)))
                    a))
           say (fn [cid i]
                 (attempt (fn []
                            (transport/received!
                              srv
                              cid
                              {:type :subscribe :sub i :pattern '{:n ?n}}))))
           a (open "a")
           b (open "b")
           sa (say "a" id)
           sb (say "b" :x)]
       (swap! db update :n inc)
       (let [n (attempt (fn [] (server/notify! srv)))]
         {:subscribe-a sa
          :subscribe-b sb
          :notify n
          :a-only-encode-errors (and (boolean (seq @a))
                                     (every? #{[:error :encode]} @a))
          :b (mapv first @b)
          :reported (boolean (seq @errs))}))
     {:subscribe-a :returned
      :subscribe-b :returned
      :notify :returned
      :a-only-encode-errors true
      :b [:snapshot :push]
      :reported true})
  ;=> true
)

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

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync.connection :as conn])

  ;; a fake transport: what open! is given
  (defrecord R [a])
  (def opens (atom []))
  (def t (reify transport/Transport (open! [_ _ _ cbs] (swap! opens conj cbs))))
  (def lenient (format/transit-json {:strict? false}))
  (def c (connect t {:formats [lenient (format/edn)] :retry-ms [60000 60000]}))
  (defn sub! [id] (conn/subscribe! c id {:x (->R 1)} (fn [_]) (fn [_])))

  ;; while closed, before any channel: checked in each format the
  ;; transport may take, so strict EDN refuses the record
  (sub! :a) ;throws=>> #:error{:message "No handler for sg.flybot.lasagna.remote.sync.R"}

  ;; once the channel took the lenient format, the record goes
  (def sent (atom []))
  ((:on-open (first @opens)) (reify transport/Channel
                               (send! [_ m] (swap! sent conj m))
                               (close! [_ _])
                               (wire-format [_] lenient)))
  (sub! :b)
  (-> @sent peek :sub) ;=> :b

  ;; and is checked in that format while closed again
  ((:on-close (first @opens)))
  (open? c) ;=> false
  (sub! :c) ;=> nil
  (close! c)

  ;; :formats must have one
  (connect t {:formats []}) ;throws=>> #:error{:message #"at least one format"}
  )
