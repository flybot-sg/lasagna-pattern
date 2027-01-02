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
          "Send `msg` on channel `ch`. Nil, or what it threw, any `Throwable`."
          [ch msg]
          (try (transport/send! ch msg) nil (catch Throwable e e))))

#?(:clj
     (defn- client-of
       "The id of the client whose subscription `id` is; nil when it is no
      client's."
       {:examples {[["a" :s]] "a"
                   [["a" nil]] "a"
                   [["a"]] nil
                   [["a" :s :t]] nil
                   [:s] nil
                   [nil] nil}}
       [id]
       (when (and (vector? id) (= 2 (count id))) (first id))))

#?(:clj
     (defn- report!
       "Give `e` and `request` to `on-error`; whatever that throws, any
      `Throwable`, is dropped. Without one, print a warning saying `what`
      happened; `what` is nil when another reports it."
       [on-error e request what]
       (cond on-error (try (on-error e request) (catch Throwable _ nil))
             what (binding [*out* *err*]
                    (println
                      (str "remote.sync: " what ", give :on-error to log it -")
                      (ex-message e))))))

#?(:clj
     (defn- encode-answers
       "What to send a client in place of `msg`, which could not be encoded,
      in the order to try them: the `encode-errors` of its subscription. For
      a `:reject` of a change, they come first as `:reject`s with its
      `:change-id`, as the client ends a change only on an answer with its
      id; the plain errors are left for a `:change-id` that the format
      cannot carry."
       {:examples {[{:type :reject :sub :mine :change-id 7 :error {:type :db}}]
                     [{:type :reject
                       :sub :mine
                       :change-id 7
                       :error {:type :encode :message "Internal server error"}}
                      {:type :reject
                       :sub {::unencodable ":mine"}
                       :change-id 7
                       :error {:type :encode :message "Internal server error"}}
                      {:type :error
                       :sub :mine
                       :error {:type :encode :message "Internal server error"}}
                      {:type :error
                       :sub {::unencodable ":mine"}
                       :error {:type :encode :message "Internal server error"}}]
                   [{:type :reject :sub :mine :error {:type :db}}]
                     [{:type :error
                       :sub :mine
                       :error {:type :encode :message "Internal server error"}}
                      {:type :error
                       :sub {::unencodable ":mine"}
                       :error {:type :encode :message "Internal server error"}}]
                   [{:type :snapshot :sub :mine :data {:n 1}}]
                     [{:type :error
                       :sub :mine
                       :error {:type :encode :message "Internal server error"}}
                      {:type :error
                       :sub {::unencodable ":mine"}
                       :error {:type :encode
                               :message "Internal server error"}}]}}
       [msg]
       (let [errors (encode-errors (:sub msg))]
         (if (and (= :reject (:type msg)) (contains? msg :change-id))
           (into (mapv #(assoc %
                          :type :reject
                          :change-id (:change-id msg))
                   errors)
                 errors)
           errors))))

#?(:clj
     (defn- tell!
       "Send `msg`, with the client's own subscription id, to a connected
      client. One that cannot be encoded, e.g. for a value with no handler,
      is reported and the client hears of it, as `encode-answers` says:
      nothing else fails."
       [on-error {ch :channel request :request} msg]
       (when-let [e (send-failure ch msg)]
         (report! on-error e request "a message cannot be encoded")
         ;; the first that goes
         (some #(nil? (send-failure ch %)) (encode-answers msg)))))

#?(:clj
     (defn- sender
       "The `:send` of the inner server: a fn sending a message to the client
      whose subscription it is for, when that is connected."
       [conns on-error]
       (fn [{id :sub :as msg}]
         (when-let [conn (get-in @conns [:open (client-of id)])]
           (tell! on-error conn (assoc msg :sub (second id)))))))

#?(:clj
     (defn- latest-connection
       "The newest connection of client `cid` in `conns`: the open one, else
      the one it lost. Nil when neither is known."
       {:examples {[{:open {"a" {:channel :ch}} :lost {}} "a"] {:channel :ch}
                   [{:open {} :lost {"a" {:channel :ch}}} "a"] {:channel :ch}
                   [{:open {} :lost {}} "a"] nil}}
       [{:keys [open lost]} cid]
       (or (get open cid) (get lost cid))))

#?(:clj
     (defn- tree-source
       "Where a subscription's data comes from now, `tree` having been given
      to it under connection `conn`, and `now` being its client's latest
      one, nil when none is known: `[:request request]`, to be built from
      the request of a newer connection, else `[:call f]` for a `tree` that
      is a fn, or `[:value tree]`."
       {:examples {[{:request {:who 1}} {:request {:who 2}} {:n 1}] [:request
                                                                     {:who 2}]
                   [nil {:request {:who 2}} {:n 1}] [:request {:who 2}]
                   [{:request {:who 1}} nil {:n 1}] [:value {:n 1}]
                   [:same :same {:n 1}] [:value {:n 1}]
                   [:same :same inc] [:call inc]
                   [nil nil nil] [:value nil]}}
       [conn now tree]
       (cond (not (identical? conn (or now conn))) [:request (:request now)]
             (fn? tree) [:call tree]
             :else [:value tree])))

#?(:clj
     (defn- build-tree
       "The data tree of `request`. One that fails to build, with any
      `Throwable`, is reported, then left to sync, which takes it as
      unavailable: never as one showing nothing, which would wipe the client
      and refuse its changes (#51)."
       [{:keys [data on-error]} request]
       (try (data request)
            (catch Throwable e (report! on-error e request nil) (throw e)))))

#?(:clj
     (defn- tree-while-on
       "A subscription's `:data`, a fn: `tree`, or what it returns when a fn,
      while `conn` is the latest connection of client `cid`; from then on,
      the tree of the latest one's request."
       [{:keys [conns] :as ctx} conn cid tree]
       (fn []
         (let [[source x]
                 (tree-source conn (latest-connection @conns cid) tree)]
           (case source
             :request (build-tree ctx x)
             :call (x)
             :value x)))))

#?(:clj
     (defn- given-tree
       "`(tree-of id)`, given in process to subscription `id`: for a
      client's, until the client opens a new connection."
       [{:keys [conns] :as ctx} id tree-of]
       (if-let [cid (client-of id)]
         (let [conn (latest-connection @conns cid)]
           (tree-while-on ctx conn cid (tree-of id)))
         (tree-of id))))

#?(:clj
     (defn- receive-opts
       "`opts` of `server/receive!` for subscription `id`, its `:data`, if
      any, as `given-tree`."
       [ctx id opts]
       (cond-> opts
         (contains? opts :data) (update :data
                                        #(given-tree ctx id (constantly %))))))

#?(:clj
     (defn- resync-opts
       "`opts` of `server/resync!`, its `:data`, if any, a fn of the id that
      answers as `given-tree`."
       [ctx opts]
       (cond-> opts
         (contains? opts :data)
           (update :data
                   (fn [tree]
                     (let [tree-of (if (fn? tree) tree (constantly tree))]
                       #(given-tree ctx % tree-of)))))))

#?(:clj
     (defn- without-unneeded
       "The connections `conns` without the lost ones that no subscription
      needs, `ids` being the ids of the subscriptions there are."
       {:examples {[{:open {} :lost {"a" {:channel :a} "b" {:channel :b}}}
                    [["a" :s] ["a" :t] :in-process]]
                     {:open {} :lost {"a" {:channel :a}}}
                   [{:open {"a" {:channel :a}} :lost {"b" {:channel :b}}} []]
                     {:open {"a" {:channel :a}} :lost {}}
                   [{:open {} :lost {}} [["a" :s]]] {:open {} :lost {}}}}
       [conns ids]
       (update conns :lost select-keys (map client-of ids))))

#?(:clj (defn- forget-unneeded!
          "Drop the lost connections that no subscription needs."
          [{:keys [conns inner]}]
          (swap! conns #(without-unneeded %
                                          (subscription/subscriptions
                                            (server/registry inner))))))

#?(:clj
     (defn- incoming
       "What is to be done with `msg`, untrusted, from client `cid`:
      `{:refuse error-message}` for what did not decode or is no message,
      else `{:receive msg :with-data? boolean}`, `msg` with the
      subscription's id in the registry, and the client's data only when it
      subscribes. Malformed fields are left to sync's own message check."
       {:examples
          {["a" {:type :subscribe :sub :s}]
             {:receive {:type :subscribe :sub ["a" :s]} :with-data? true}
           ["a" {:type :unsubscribe :sub :s}]
             {:receive {:type :unsubscribe :sub ["a" :s]} :with-data? false}
           ["a" {:type :subscribe}] {:receive {:type :subscribe :sub ["a" nil]}
                                     :with-data? true}
           ["a" {:type "subscribe" :sub :s}]
             {:refuse {:type :error
                       :sub :s
                       :error {:type :bad-message
                               :message "Not a sync message"}}}
           ["a" nil] {:refuse {:type :error
                               :sub nil
                               :error {:type :bad-message
                                       :message "Not a sync message"}}}}}
       [cid msg]
       (if (and (map? msg) (keyword? (:type msg)))
         {:receive (assoc msg :sub [cid (:sub msg)])
          :with-data? (= :subscribe (:type msg))}
         {:refuse {:type :error
                   :sub (when (map? msg) (:sub msg))
                   :error {:type :bad-message
                           :message "Not a sync message"}}})))

#?(:clj
     (defn- left-attached
       "The ids of the subscriptions to detach once `msg` of client `cid` has
      been handled, `open` being the clients connected by then, by their
      ids: the one that `msg` subscribed, when the client is no longer
      connected. Its channel closed meanwhile, which detached only the
      subscriptions there were at that moment."
       {:examples {[{} "a" {:type :subscribe :sub :s}] [["a" :s]]
                   [{"b" {}} "a" {:type :subscribe :sub :s}] [["a" :s]]
                   [{"a" {}} "a" {:type :subscribe :sub :s}] []
                   [{} "a" {:type :subscribe}] [["a" nil]]
                   [{} "a" {:type :unsubscribe :sub :s}] []
                   [{} "a" {:type :change :sub :s}] []}}
       [open cid msg]
       (if (and (= :subscribe (:type msg)) (not (contains? open cid)))
         [[cid (:sub msg)]]
         [])))

#?(:clj
     (defn- answer-thrown!
       "Report what an `answerable` accept threw, `e`, and reject the change.
      Any other exception is thrown again."
       [on-error e request]
       (let [refuse! (::refuse! (ex-data e))]
         (when-not refuse! (throw e))
         ;; the client is answered whatever :on-error does
         (try (report! on-error (ex-cause e) request ":accept threw")
              (catch Throwable _ nil))
         (refuse!))))

#?(:clj
     (defn- detach-left!
       "Detach what `msg` of client `cid`, now handled, left attached, as
      `left-attached` says. One step for `open-channel!`, by the monitor of
      `conns`: what the client subscribes on a newer connection is never
      detached by this."
       [{:keys [conns inner]} cid msg]
       (locking conns
         (server/detach! inner (left-attached (:open @conns) cid msg)))))

#?(:clj
     (defn- hand-on!
       "Hand `msg` of client `cid`, connected by `conn`, to the inner server,
      as `incoming` says. The channel may close meanwhile: a subscription
      that this leaves attached is detached."
       [{:keys [inner on-error] :as ctx} conn cid msg
        {:keys [receive with-data?]}]
       (let [request (:request conn)]
         (try (server/receive!
                inner
                receive
                (if with-data?
                  {:data (tree-while-on ctx conn cid #(build-tree ctx request))}
                  {}))
              (catch clojure.lang.ExceptionInfo e
                (answer-thrown! on-error e request))
              (finally (detach-left! ctx cid msg))))))

#?(:clj (defn- receive-from!
          "Handle `msg` from client `cid`. False when it is not connected."
          [{:keys [conns on-error] :as ctx} cid msg]
          (if-let [conn (get-in @conns [:open cid])]
            (let [{:keys [refuse] :as step} (incoming cid msg)]
              (if refuse
                (tell! on-error conn refuse)
                (hand-on! ctx conn cid msg step))
              true)
            false)))

#?(:clj
     (defn- channel-opened
       "The connections `conns` once client `cid` has opened `conn`,
      `{:channel :request}`: it is the client's open one, in place of any
      earlier one, open or lost."
       {:examples {[{:open {} :lost {}} "a" {:channel :ch :request {}}]
                     {:open {"a" {:channel :ch :request {}}} :lost {}}
                   [{:open {"b" {:channel :b}} :lost {"a" {:channel :ch}}} "a"
                    {:channel :ch2}]
                     {:open {"a" {:channel :ch2} "b" {:channel :b}} :lost {}}
                   [{:open {"a" {:channel :ch}} :lost {}} "a" {:channel :ch2}]
                     {:open {"a" {:channel :ch2}} :lost {}}}}
       [conns cid conn]
       (-> conns
           (assoc-in [:open cid] conn)
           (update :lost dissoc cid))))

#?(:clj
     (defn- replaced-channel
       "The channel to close when client `cid` opens channel `ch`, `conns`
      being the connections before: the one it had open. Nil when there is
      none, or it is `ch` itself."
       {:examples {[{:open {"a" {:channel :ch}} :lost {}} "a" :ch2] :ch
                   [{:open {"a" {:channel :ch}} :lost {}} "a" :ch] nil
                   [{:open {} :lost {"a" {:channel :ch}}} "a" :ch2] nil
                   [{:open {"b" {:channel :b}} :lost {}} "a" :ch] nil}}
       [conns cid ch]
       (let [prev (get-in conns [:open cid :channel])]
         (when (not= prev ch) prev))))

#?(:clj
     (defn- open-channel!
       "Client `cid` is connected by `conn` from now on; the channel it had
      before is closed. Waits, by the monitor of `conns`, while
      subscriptions are being detached (`drop-channel!`, `detach-left!`)."
       [{:keys [conns]} cid conn]
       (let [[old _] (locking conns (swap-vals! conns channel-opened cid conn))]
         ;; not under the monitor: closing a channel is the transport's work
         (when-let [prev (replaced-channel old cid (:channel conn))]
           (transport/close! prev "Replaced by a new connection")))))

#?(:clj
     (defn- channel-closed
       "The connections `conns` once channel `ch` of client `cid` has closed:
      the client's connection is lost. `conns` itself when `ch` is not the
      channel the client has open, e.g. as a new one replaced it."
       {:examples {[{:open {"a" {:channel :ch}} :lost {}} "a" :ch]
                     {:open {} :lost {"a" {:channel :ch}}}
                   [{:open {"a" {:channel :ch2}} :lost {}} "a" :ch]
                     {:open {"a" {:channel :ch2}} :lost {}}
                   [{:open {} :lost {"a" {:channel :ch}}} "a" :ch]
                     {:open {} :lost {"a" {:channel :ch}}}
                   [{:open {} :lost {}} "a" :ch] {:open {} :lost {}}}}
       [conns cid ch]
       (let [conn (get-in conns [:open cid])]
         (if (and conn (= ch (:channel conn)))
           (-> conns
               (update :open dissoc cid)
               (assoc-in [:lost cid] conn))
           conns))))

#?(:clj
     (defn- drop-channel!
       "Channel `ch` of client `cid` has closed: when it was the one the
      client had open, its subscriptions are detached. That is one step with
      the client's removal for `open-channel!`, by the monitor of `conns`:
      what the client subscribes on a newer connection is never detached by
      the close of an older channel."
       [{:keys [conns inner] :as ctx} cid ch]
       (when (locking conns
               (let [[old new] (swap-vals! conns channel-closed cid ch)]
                 (when-not (identical? old new)
                   (server/detach! inner
                                   (filter #(own? cid %)
                                     (subscription/subscriptions
                                       (server/registry inner))))
                   true)))
         (forget-unneeded! ctx))))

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
                      throws (any `Throwable`), only that client's tree is
                      unavailable: the client is sent
                      none of its data and keeps what it holds, and its
                      subscription and changes are answered `:unavailable`
                      and sent again until the tree builds (see `sync`).
      - `:on-error` — fn of `[throwable request]`, called when `:data`
                      throws, `:accept` throws on a client's change, or a
                      message to the client cannot be encoded or sent, with
                      any `Throwable`, e.g. to log it (default: a warning on
                      stderr for the last two, as the registry reports
                      `:data`). What it throws itself is dropped. It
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

      A message to a client that cannot be encoded in its format, or whose
      sending throws, goes to
      `:on-error`, and the client gets an `:error` of `:type` `:encode` in
      its place. In place of a `:reject` it gets a `:reject` with the same
      `:change-id`, whose `:error` has the `:type` `:encode` and does not
      say what could not be encoded: the change is rolled back and not sent
      again. The `:sub` is the subscription's id or, where the format
      cannot carry the id itself, `{::unencodable text}` with the id as
      printed. Nothing of this, be it an Error or an Exception, is thrown to
      the caller of `server/notify!`,
      `resync!` or `transport/received!`, and every other subscription and
      client still gets its messages.

      When a client's channel closes, every subscription of the client is
      detached, including one whose `:subscribe` is still being handled at
      that moment: that one once it has been handled, unless the client is
      connected again by then.

      Subscription ids in the registry are `[client-id sub]`."
       [{:keys [registry data accept formats handlers on-error]}]
       (assert (fn? data) "start needs a :data function of the request")
       (let [formats (formats-of "start" formats handlers)
             ;; client-id -> {:channel :request}, held here only: `:open`, the
             ;; connected clients; `:lost`, the last connection of those that
             ;; are not, while they have subscriptions
             conns (atom {:open {} :lost {}})
             inner (server/start (cond-> {:registry registry
                                          :send (sender conns on-error)}
                                   accept (assoc :accept (answerable accept))))
             ;; what the functions that the methods pass on to work with
             ctx {:conns conns :inner inner :data data :on-error on-error}]
         (reify
           server/Server
             (registry [_] (server/registry inner))
             (receive! [_ msg] (as-thrown #(server/receive! inner msg)))
             (receive! [_ msg opts]
               (as-thrown #(server/receive!
                             inner
                             msg
                             (receive-opts ctx (:sub msg) opts))))
             (resync! [_ pred] (server/resync! inner pred))
             (resync! [_ pred opts]
               (server/resync! inner pred (resync-opts ctx opts)))
             (detach! [_ ids] (server/detach! inner ids))
             (expire! [_ ttl]
               (let [r (server/expire! inner ttl)]
                 (forget-unneeded! ctx)
                 r))
             (notify! [_] (server/notify! inner))
             (notify! [_ opts] (server/notify! inner opts))
           Clients
             (clients [_] (update-vals (:open @conns) :request))
             (disconnect! [_ cid]
               (some-> (get-in @conns [:open cid :channel])
                       (transport/close! "Disconnected by the server")))
           transport/Hub
             (formats [_] formats)
             (opened! [_ cid request ch]
               (open-channel! ctx cid {:channel ch :request request}))
             (received! [_ cid msg] (receive-from! ctx cid msg))
             (closed! [_ cid ch] (drop-channel! ctx cid ch))))))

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
     then drops what the new tree no longer shows.

     A channel still being opened is covered too: if it opens, it is closed
     at once, unused and not told as `:open`. The new one is opened once
     the old one has closed or failed to open, after the reconnect delay.
     Does nothing when the connection was closed for good.")
  (close! [c]
    "Close the connection for good: no more reconnecting. A reconnect
     already scheduled is not carried out, and a channel still being opened
     is closed at once if it opens, unused."))

(defn- new-link
  "The state of a client's connection before it first opens, its link:
   `:channel`, the channel while open; `:last-format`, the format the last
   channel used; `:stopped?`, whether it was closed for good; `:retry-ms`,
   `[first max]` reconnect delays; `:delay-ms`, the next one. From the first
   attempt to open it on, also `:outdated?`, whether a reconnect was asked
   for since the last attempt began (see `link-begun`, `link-outdated`).
   Where there are any, also `:unsent`, the `:unsubscribe` messages dropped
   while closed, for the next channel (see `link-sending`), and `:opening`,
   the channel they are being sent on before it is used as `:channel` (see
   `link-advanced`)."
  {:examples {[[20 60000]] {:channel nil
                            :last-format nil
                            :stopped? false
                            :retry-ms [20 60000]
                            :delay-ms 20}}}
  [retry-ms]
  {:channel nil
   :last-format nil
   :stopped? false
   :retry-ms retry-ms
   :delay-ms (first retry-ms)})

(defn- formats-to-check
  "The formats that a message sent while `link` is closed must be encodable
   in: the one last used or, before any, each of `formats`, those the
   transport may take."
  {:examples {[{:last-format :edn} [:transit :edn]] [:edn]
              [{:last-format nil} [:transit :edn]] [:transit :edn]}}
  [link formats]
  (if-let [f (:last-format link)]
    [f]
    formats))

(defn- unsent-after
  "The `:unsubscribe` messages to send once a channel opens, `unsent` being
   those so far, when `msg` is dropped: an `:unsubscribe` is added, once for
   each subscription, and a `:subscribe` takes back the one of its
   subscription. Any other message changes nothing."
  {:examples {[nil {:type :unsubscribe :sub :a}] [{:type :unsubscribe :sub :a}]
              [[{:type :unsubscribe :sub :a}] {:type :unsubscribe :sub :a}]
                [{:type :unsubscribe :sub :a}]
              [[{:type :unsubscribe :sub :a}] {:type :unsubscribe :sub :b}]
                [{:type :unsubscribe :sub :a} {:type :unsubscribe :sub :b}]
              [[{:type :unsubscribe :sub :a} {:type :unsubscribe :sub :b}]
               {:type :subscribe :sub :a}]
                [{:type :unsubscribe :sub :b}]
              [nil {:type :subscribe :sub :a}] []
              [[{:type :unsubscribe :sub :a}] {:type :change :sub :a}]
                [{:type :unsubscribe :sub :a}]}}
  [unsent msg]
  (let [others (filterv #(not= (:sub msg) (:sub %)) unsent)]
    (case (:type msg)
      :unsubscribe (conj others msg)
      :subscribe others
      unsent)))

(defn- link-sending
  "`link` as `msg` is sent: `link` itself while it is open; while closed,
   when `msg` is dropped, with the `:unsent` that `unsent-after` says."
  {:examples {[{:channel :ch} {:type :unsubscribe :sub :a}] {:channel :ch}
              [{:channel nil} {:type :unsubscribe :sub :a}]
                {:channel nil :unsent [{:type :unsubscribe :sub :a}]}
              [{:channel nil :unsent [{:type :unsubscribe :sub :a}]}
               {:type :subscribe :sub :a}]
                {:channel nil :unsent []}}}
  [link msg]
  (if (:channel link) link (update link :unsent unsent-after msg)))

(defn- send-on-link!
  "Send `msg` on the channel of `link`, an atom. While closed it is dropped,
   but encoded all the same, so that a value with no handler always throws;
   an `:unsubscribe` is kept for the next channel (see `link-sending`)."
  [link formats msg]
  (let [now (swap! link link-sending msg)]
    (if-let [ch (:channel now)]
      (transport/send! ch msg)
      (run! #(format/encode % msg) (formats-to-check now formats)))))

(defn- link-refuses?
  "Whether `link` is not to use a channel of the attempt last begun: it was
   stopped, or a reconnect was asked for since."
  {:examples {[{:stopped? false}] false
              [{:stopped? false :outdated? false}] false
              [{:stopped? false :outdated? true}] true
              [{:stopped? true :outdated? false}] true
              [{:stopped? true :outdated? true}] true}}
  [link]
  (boolean (or (:stopped? link) (:outdated? link))))

(defn- link-opened
  "`link` once channel `ch`, of wire format `fmt`, has opened. The reconnect
   delay stays: a channel that opens may still be ended at once. `link`
   itself when it refuses the channel (`link-refuses?`): that is then not to
   be used."
  {:examples
     {[{:channel nil :last-format nil :stopped? false :delay-ms 80} :ch :edn]
        {:channel :ch :last-format :edn :stopped? false :delay-ms 80}
      [{:channel nil :last-format nil :stopped? true :delay-ms 80} :ch :edn]
        {:channel nil :last-format nil :stopped? true :delay-ms 80}}}
  [link ch fmt]
  (if (link-refuses? link)
    link
    (assoc link
      :channel ch
      :last-format fmt)))

(defn- link-uses?
  "Whether `link` is open on channel `ch`: not when that has closed or been
   replaced since it opened, nor when the link was stopped or a reconnect
   asked for."
  {:examples {[{:channel :ch :stopped? false} :ch] true
              [{:channel nil :stopped? false} :ch] false
              [{:channel :ch2 :stopped? false} :ch] false
              [{:channel :ch :stopped? true} :ch] false
              [{:channel nil :stopped? true} :ch] false}}
  [link ch]
  (and (not (link-refuses? link)) (= ch (:channel link))))

(defn- next-unsent
  "The message of `link` to send next on channel `ch`, which is opening. Nil
   when none is left, and when `ch` is not to be used: it has closed
   meanwhile, or the link refuses it."
  {:examples {[{:opening :ch :unsent [{:sub :a} {:sub :b}]} :ch] {:sub :a}
              [{:opening :ch :unsent []} :ch] nil
              [{:opening :ch} :ch] nil
              [{:unsent [{:sub :a}]} :ch] nil
              [{:opening :ch2 :unsent [{:sub :a}]} :ch] nil
              [{:opening :ch :stopped? true :unsent [{:sub :a}]} :ch] nil
              [{:opening :ch :outdated? true :unsent [{:sub :a}]} :ch] nil}}
  [link ch]
  (when (and (= ch (:opening link)) (not (link-refuses? link)))
    (first (:unsent link))))

(defn- link-advanced
  "`link` one step further in opening channel `ch`, of wire format `fmt`:
   without its `next-unsent`, which is then to be sent, or, when there is
   none, as `link-opened` says. `link` itself when `ch` is not opening any
   more, as it has closed."
  {:examples
     {[{:channel nil :opening :ch :unsent [{:sub :a} {:sub :b}]} :ch :edn]
        {:channel nil :opening :ch :unsent [{:sub :b}]}
      [{:channel nil :opening :ch :unsent []} :ch :edn]
        {:channel :ch :last-format :edn :unsent []}
      [{:channel nil :opening :ch} :ch :edn] {:channel :ch :last-format :edn}
      [{:channel nil :unsent [{:sub :a}]} :ch :edn] {:channel nil
                                                     :unsent [{:sub :a}]}
      [{:channel nil :opening :ch :stopped? true :unsent [{:sub :a}]} :ch :edn]
        {:channel nil :stopped? true :unsent [{:sub :a}]}}}
  [link ch fmt]
  (cond (not= ch (:opening link)) link
        (next-unsent link ch) (update link :unsent #(vec (rest %)))
        :else (dissoc (link-opened link ch fmt) :opening)))

(defn- advance-link!
  "Open `link`, an atom, on channel `ch`, having sent its `:unsent` on it
   first, as `link-advanced` says. Returns the link's state after that. One
   that the channel's format cannot carry is passed over, and does not keep
   the channel from opening."
  [link ch]
  (let [fmt (transport/wire-format ch)]
    (swap! link assoc :opening ch)
    (loop []
      (let [[before now] (swap-vals! link link-advanced ch fmt)]
        (if-let [msg (next-unsent before ch)]
          (do (try (transport/send! ch msg)
                   (catch #?(:clj Throwable
                             :cljs :default)
                     _
                     nil))
              (recur))
          now)))))

(defn- on-link-open!
  "Channel `ch` has opened: use it, or close it when the link refuses it, as
   it was stopped or a reconnect asked for since the attempt began.
   What was unsubscribed while closed is sent first, before the link is open
   to anything else, so that no unsubscribe follows a subscribe of the same
   name. The subscriptions are sent again before `on-status` is told `:open`,
   so that what it sends reaches the server after them. It is not told when
   `ch` is no longer in use by then, e.g. as it closed meanwhile."
  [{:keys [link c on-status]} ch]
  (let [now (advance-link! link ch)]
    (cond (link-refuses? now) (transport/close! ch "Closed by the client")
          (link-uses? now ch) (do (conn/resubscribe! c (fn [_]))
                                  (when (link-uses? @link ch)
                                    (on-status :open))))))

(defn- link-received
  "`link` once a message from the server has been received: the connection
   works, so the reconnect delay is the first again."
  {:examples {[{:retry-ms [20 60000] :delay-ms 320}] {:retry-ms [20 60000]
                                                      :delay-ms 20}
              [{:retry-ms [20 60000] :delay-ms 20}] {:retry-ms [20 60000]
                                                     :delay-ms 20}}}
  [link]
  (assoc link :delay-ms (first (:retry-ms link))))

(defn- on-link-message!
  "`msg` has been received from the server."
  [{:keys [link c]} msg]
  (swap! link link-received)
  (conn/receive! c msg))

(defn- retry-wait
  "The milliseconds to wait before `link`, now closed, is opened again; nil
   when it was stopped and is not to be."
  {:examples {[{:stopped? false :delay-ms 40}] 40
              [{:stopped? true :delay-ms 40}] nil}}
  [link]
  (when-not (:stopped? link) (:delay-ms link)))

(defn- link-retried
  "`link` once a reconnect after its `retry-wait` is settled: the next delay
   is twice as long, up to the max. `link` itself when it was stopped."
  {:examples {[{:stopped? false :retry-ms [20 60000] :delay-ms 20}]
                {:stopped? false :retry-ms [20 60000] :delay-ms 40}
              [{:stopped? false :retry-ms [500 30000] :delay-ms 16000}]
                {:stopped? false :retry-ms [500 30000] :delay-ms 30000}
              [{:stopped? false :retry-ms [500 30000] :delay-ms 30000}]
                {:stopped? false :retry-ms [500 30000] :delay-ms 30000}
              [{:stopped? true :retry-ms [20 60000] :delay-ms 20}]
                {:stopped? true :retry-ms [20 60000] :delay-ms 20}}}
  [{[_ max-ms] :retry-ms :as link}]
  (if (:stopped? link) link (update link :delay-ms #(min max-ms (* 2 %)))))

(defn- link-closed
  "`link` once its channel has closed, or failed to open: it has none, open
   or opening. What is `:unsent` stays for the next one."
  {:examples {[{:channel :ch :last-format :edn}] {:channel nil
                                                  :last-format :edn}
              [{:channel nil :opening :ch :unsent [{:sub :b}]}]
                {:channel nil :unsent [{:sub :b}]}
              [{:channel nil}] {:channel nil}}}
  [link]
  (-> link
      (assoc :channel nil)
      (dissoc :opening)))

(defn- on-link-close!
  "The channel has closed, or failed to open: call `open!` after the
   reconnect delay, unless the link was stopped, also by `on-status`."
  [{:keys [link on-status]} open!]
  (let [[before _] (swap-vals! link link-closed)]
    (when (:channel before) (on-status :closed)))
  (let [[before _] (swap-vals! link link-retried)]
    (when-let [ms (retry-wait before)] (after-ms ms open!))))

(defn- link-begun
  "`link` as an attempt to open a channel begins: its request is yet to be
   made, so it is not outdated."
  {:examples {[{:channel nil :stopped? false}]
                {:channel nil :stopped? false :outdated? false}
              [{:channel nil :stopped? false :outdated? true}]
                {:channel nil :stopped? false :outdated? false}
              [{:channel nil :stopped? true :outdated? true}]
                {:channel nil :stopped? true :outdated? false}}}
  [link]
  (assoc link :outdated? false))

(defn- link-opens?
  "Whether an attempt to open a channel for `link` that is due now, the first
   or a reconnect after its delay, is to be made: not when the link was
   stopped, also since the attempt was scheduled."
  {:examples {[{:channel nil :stopped? false :outdated? false}] true
              [{:channel nil :stopped? false :outdated? true}] true
              [{:channel nil :stopped? true :outdated? false}] false
              [{:channel nil :stopped? true :outdated? true}] false}}
  [link]
  (not (:stopped? link)))

(defn- open-link!
  "Open a channel for the connection `ctx`, and again whenever it closes.
   Does nothing once the link was stopped (`link-opens?`)."
  [{:keys [transport client-id formats link] :as ctx}]
  ;; before the transport makes its request: a reconnect asked for from here
  ;; on outdates this attempt
  (when (link-opens? (swap! link link-begun))
    (transport/open!
      transport
      client-id
      formats
      {:on-open (fn [ch] (on-link-open! ctx ch))
       :on-message (fn [msg] (on-link-message! ctx msg))
       :on-close (fn [] (on-link-close! ctx (fn [] (open-link! ctx))))})))

(defn- close-link!
  "Close the channel that `link`, the state and not its atom, has open, if
   any."
  [link]
  (some-> (:channel link)
          (transport/close! "Closed by the client")))

(defn- link-outdated
  "`link` once a reconnect is asked for: the channel it has, or the attempt
   to open one that has begun, is of an old request and not to be used."
  {:examples {[{:channel nil :stopped? false :outdated? false}]
                {:channel nil :stopped? false :outdated? true}
              [{:channel :ch :stopped? false :outdated? false}]
                {:channel :ch :stopped? false :outdated? true}
              [{:channel nil :stopped? false :outdated? true}]
                {:channel nil :stopped? false :outdated? true}}}
  [link]
  (assoc link :outdated? true))

(defn- linked-connection
  "The `conn/Connection` `c` that is also the `Client` of `link`, an atom."
  [{:keys [link c client-id]}]
  (reify
    conn/Connection
      (view [_ id] (conn/view c id))
      (data [_ id] (conn/data c id))
      (subscribe! [_ id pattern listener cb]
        (conn/subscribe! c id pattern listener cb))
      (subscribe! [_ id pattern opts listener cb]
        (conn/subscribe! c id pattern opts listener cb))
      (listen! [_ id listener] (conn/listen! c id listener))
      (restore! [_ cb] (conn/restore! c cb))
      (unsubscribe! [_ id cb] (conn/unsubscribe! c id cb))
      (change! [_ id f cb] (conn/change! c id f cb))
      (change! [_ id f opts cb] (conn/change! c id f opts cb))
      (resubscribe! [_ cb] (conn/resubscribe! c cb))
      (receive! [_ msg] (conn/receive! c msg))
    Client
      (open? [_] (some? (:channel @link)))
      (client-id [_] client-id)
      (reconnect! [_] (close-link! (swap! link link-outdated)))
      (close! [_] (close-link! (swap! link assoc :stopped? true)))))

(defn connect
  "A `sync.connection` over `transport`, a `transport/Transport`, e.g.
   `(remote.sync.ws/transport url)`. Options: those of `conn/connect` except
   `:send` (`:replica`, `:delta`, `:store`, `:on-store-error`, `:resolve`),
   and:
   - `:client-id`  — this client's id (default a random UUID); keep it
                     across restarts, with the store, to resume after one
   - `:retry-ms`   — `[first max]` reconnect delays (default
                     `[500 30000]`), doubling with each further reconnect,
                     whether the attempt failed to open or opened and was
                     then ended; back to the first only once a message from
                     the server has been received on the connection
   - `:on-status`  — fn called with `:open` or `:closed`; with `:open` each
                     time the channel opens, after `resubscribe!`: what it
                     does then, e.g. a change or a new subscription, reaches
                     the server after the existing subscriptions. A channel
                     that closes before `resubscribe!` is done is told only
                     as `:closed`.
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

   An `unsubscribe!` made while the channel is closed is answered at once,
   and the server is told of it, once, when the channel next opens, before
   the subscriptions are sent again. One subscribed again under the same
   name in the meantime stands.

   A message that cannot be encoded (e.g. a value with no handler) is
   answered through the callback, as `{:error {:type :send}}`, by `change!`,
   which rolls the change back, by `unsubscribe!`, and by `resubscribe!`,
   which still sends the others. `subscribe!` throws it to the caller, and
   keeps the subscription for the next `resubscribe!`. Such a message does
   not keep the channel from being told as `:open`.

   Returns a `conn/Connection` and a `Client`. Use `close!` to stop it,
   `reconnect!` after the session changed."
  [transport
   {:keys [client-id retry-ms on-status on-restore handlers formats]
    :or {retry-ms [500 30000] on-status (fn [_]) on-restore (fn [_])}
    :as opts}]
  (let [formats (formats-of "connect" formats handlers)
        ;; the connection's state, held here only
        link (atom (new-link retry-ms))
        c (conn/connect (assoc (select-keys opts
                                            [:replica :delta :store
                                             :on-store-error :handlers
                                             :resolve])
                          :send (fn [msg] (send-on-link! link formats msg))))
        ;; what the functions that the handlers pass on to work with
        ctx {:transport transport
             :client-id (or client-id (str (random-uuid)))
             :formats formats
             :link link
             :c c
             :on-status on-status}]
    (if (:store opts)
      (conn/restore! c (fn [r] (on-restore r) (open-link! ctx)))
      (open-link! ctx))
    (linked-connection ctx)))
