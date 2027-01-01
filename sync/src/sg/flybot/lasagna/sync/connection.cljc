(ns sg.flybot.lasagna.sync.connection
  "Async client, with callbacks.

   Wraps the pure `sync/client` in a connection that sends client messages
   through a user-supplied `:send` function and takes server messages
   through `receive!`. Moving messages is the transport's job.

   Callbacks:
   - Every operation takes a single callback as its last argument, called
     exactly once with `{:result ...}` or `{:error {:type :message}}`.
   - A subscription's `listener` is called with `{:result ...}` or
     `{:error ...}` every time its result changes after the first one.

   ```clojure
   (def conn (connect {:send #(ws-send! socket %)
                       :replica (lww/replica {:actor client-id ...})}))
   ;; transport: (receive! conn msg) for every server message

   ;; :view mode: the server runs the pattern
   (subscribe! conn :posts '{:posts ?posts} listener cb)

   ;; :replica mode: the client holds a replica and runs the pattern locally
   (subscribe! conn :mine '{:posts ?posts} {:mode :replica :scope [:member]} listener cb)
   (change! conn :mine #(assoc-in % [:posts {:post/id 1} :title] \"New\") cb)
   ```

   A replica change shows in the listener at once and stays pending until
   the server acks it, or rolls back if the server rejects it. A push that
   does not apply to the version held triggers a `:resync` automatically.
   After reconnecting, call `resubscribe!`: it sends the version each
   subscription holds, so the server can send just what was missed, and
   resends pending changes.

   Offline: with a `:store`, every subscription's view and pending changes
   are saved as they change. After a restart, `restore!` loads them, and
   `listen!` attaches listeners; edits made offline stay pending until
   `resubscribe!`.

   ```clojure
   (def conn (connect {:send ... :replica ... :store (store/local-storage-store)}))
   (restore! conn (fn [{ids :result}]
                    (listen! conn :mine render!)
                    (when online? (resubscribe! conn (fn [_])))))
   ```"
  (:require [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.value :as value]
            [sg.flybot.lasagna.sync.client-view :as client-view]))

(defprotocol Connection
  "A connection, made by `connect`. It holds the client state; nothing
   else can change it."
  (view [conn id]
    "The pure client's view of subscription `id` (see `sync/view`), or nil.")
  (data [conn id]
    "Data of `:replica` subscription `id`, pending changes included.")
  (subscribe! [conn id pattern listener cb] [conn id pattern opts listener cb]
    "Subscribe `id` to `pattern`. `cb` gets the first result or an error,
     once; `listener` gets every later change. An `:unavailable` error is
     not passed on: the subscription is sent again, with backoff, and what
     the client holds stays.

     `opts`: `{:mode :replica :scope [...]}` for a replica subscription
     (default `:view` mode).")
  (listen! [conn id listener]
    "Set the listener of subscription `id`, e.g. after `restore!`, and call
     it at once with the current result when there is one.")
  (restore! [conn cb]
    "Load the subscriptions saved in the store, with their views and pending
     changes, e.g. after a restart. They have no listeners until `listen!`,
     and reach the server with `resubscribe!`. `cb` gets `{:result #{ids}}`.
     Subscriptions already in the connection are kept as they are.")
  (unsubscribe! [conn id cb]
    "Stop subscription `id`. `cb` gets `{:result id}` once the message is
     sent.")
  (change! [conn id f cb] [conn id f opts cb]
    "Edit `:replica` subscription `id`: `f` turns its data (see `data`) into
     the new data, and must be pure. The change shows in the listener at
     once. `cb` gets `{:result change-id}` when the server acks it, or
     `{:error ...}` when it rejects it, which rolls it back. An
     `:unavailable` answer (the server could not read this subscriber's
     data just then) is not a rejection: the change stays pending and is
     sent again, with backoff (see `:retry-ms`). An edit that
     changes nothing calls `cb` with `{:result nil}` right away. A change
     that `:send` throws on, e.g. holding a value the transport cannot
     encode, is rolled back too, and `cb` gets `{:error {:type :send}}`.

     `opts`: `{:paths [...]}`, where `f` changes the data, so that only they
     are compared (see `sync/change`).")
  (resubscribe! [conn cb]
    "Subscribe every known subscription again, e.g. after reconnecting, and
     resend pending replica changes. Each subscription answers with a fresh
     snapshot, delivered to its listener. `cb` gets `{:result #{ids}}` once
     the messages are sent.")
  (receive! [conn msg]
    "Apply a server message. Calls the waiting `subscribe!` or `change!`
     callback or the listener, and sends a `:resync` when a push did not
     apply."))

(defn- view* [conn id] (client-view/view (:client @(::state conn)) id))

(defn- data*
  [conn id]
  (sync/replica-data (:client @(::state conn)) id))

(defn- send! [conn msg]
  ((::send conn) msg))

(defn- subscribe-msg [id {:keys [pattern mode scope]} version]
  ;; :retry — this client sends again what is answered :unavailable
  (cond-> {:type :subscribe :sub id :pattern pattern :retry true}
    mode    (assoc :mode mode)
    scope   (assoc :scope scope)
    version (assoc :version version)))

(defn- held-version
  "The version the client holds for `id`, unless it is stale."
  [state id]
  (let [v (client-view/view (:client state) id)]
    (when-not (:stale? v) (:version v))))

(defn- persist!
  "Save subscription `id` to the store, or remove it when it is gone."
  [conn id]
  (when-let [store (::store conn)]
    (let [state @(::state conn)
          sub (get-in state [:subs id])
          done (fn [{:keys [error]}]
                 (when error ((::on-store-error conn) error)))]
      (if sub
        (sync/save-item store
                        id
                        {:sub (select-keys sub [:pattern :mode :scope])
                         :view (client-view/view (:client state) id)}
                        done)
        (sync/remove-item store id done)))))

(defn- after-ms [ms f]
  #?(:clj  (.execute (java.util.concurrent.CompletableFuture/delayedExecutor
                      ms java.util.concurrent.TimeUnit/MILLISECONDS) f)
     :cljs (js/setTimeout f ms)))

(defn- persist-soon!
  "Save subscription `id` within `:persist-ms`, once however often this is
   called meanwhile."
  [conn id]
  (when (::store conn)
    (let [ms (::persist-ms conn)]
      (if (pos? ms)
        (let [[old _] (swap-vals! (::scheduled conn) conj id)]
          (when-not (contains? old id)
            (after-ms ms (fn []
                           (swap! (::scheduled conn) disj id)
                           (persist! conn id)))))
        (persist! conn id)))))

(defn- current
  "The subscription's current result: from the server in `:view` mode, from
   running its pattern on the replica in `:replica` mode."
  [state id]
  (let [c (:client state)
        v (client-view/view c id)
        {:keys [pattern mode]} (get-in state [:subs id])]
    (cond (nil? v) nil
          (= :replica mode)
            (evaluation/run pattern (sync/replica-data c id) (:run-opts state))
          :else {:result (:result v)})))

(defn- deliver-changed!
  "Call the listener when the current result differs from the last one it
   was given (`sync/same-value?`: byte arrays by their bytes)."
  [conn id]
  (let [[old new] (swap-vals!
                    (::state conn)
                    (fn [state]
                      (assoc-in state [:delivered id] (current state id))))
        result (get-in new [:delivered id])]
    (when-not (value/same-value? result (get-in old [:delivered id]))
      (when-let [listener (get-in new [:subs id :listener])]
        (listener result)))))

(defn- subscribe*!
  ([conn id pattern listener cb]
   (subscribe*! conn id pattern {} listener cb))
  ([conn id pattern opts listener cb]
   (let [sub (assoc (select-keys opts [:mode :scope]) :pattern pattern :listener listener)]
     (swap! (::state conn) #(-> %
                                (assoc-in [:subs id] sub)
                                (assoc-in [:waiting id] cb)))
     (persist! conn id)
     (send! conn (subscribe-msg id sub (held-version @(::state conn) id))))))

(defn- listen*!
  [conn id listener]
  (let [state  (swap! (::state conn) #(-> %
                                          (assoc-in [:subs id :listener] listener)
                                          (assoc-in [:delivered id] (current % id))))
        result (get-in state [:delivered id])]
    (when result (listener result))))

(defn- restore*!
  [conn cb]
  (if-let [store (::store conn)]
    (sync/item-keys
      store
      (fn [{ids :result err :error}]
        (if err
          (cb {:error err})
          (let [loaded (atom #{})
                remaining (atom (count ids))
                finish #(when (zero? (swap! remaining dec))
                          (cb {:result @loaded}))]
            (if (empty? ids)
              (cb {:result #{}})
              (doseq [id ids]
                (sync/load-item
                  store
                  id
                  (fn [{item :result err :error}]
                    (if (or err (nil? item))
                      (when err ((::on-store-error conn) err))
                      (do (swap! (::state conn)
                            (fn [state]
                              (if (contains? (:subs state) id)
                                state
                                (cond-> (assoc-in state [:subs id] (:sub item))
                                  (:view item) (update :client
                                                       sync/restore
                                                       id
                                                       (:view item))))))
                          (swap! loaded conj id)))
                    (finish)))))))))
    (cb {:result #{}})))

(defn- forget
  [state id]
  (-> state
      (update :subs dissoc id)
      (update :waiting dissoc id)
      (update :delivered dissoc id)
      (update :client client-view/forget id)))

(defn- unsubscribe*!
  [conn id cb]
  (swap! (::state conn) forget id)
  (persist! conn id)
  (send! conn {:type :unsubscribe :sub id})
  (cb {:result id}))

(defn- change*!
  ([conn id f cb]
   (change*! conn id f {} cb))
  ([conn id f {:keys [paths]} cb]
   (if-not (= :replica (get-in @(::state conn) [:subs id :mode]))
     (cb {:error {:type :not-replica :message (str "Subscription " (pr-str id) " is not a :replica subscription")}})
     (let [change-id (random-uuid)
           msg       (volatile! nil)]
       (swap! (::state conn)
              (fn [state]
                (let [c        (:client state)
                      [c' m]   (sync/change c id change-id (f (sync/replica-data c id)) paths)]
                  (vreset! msg m)
                  (cond-> (assoc state :client c')
                    m (assoc-in [:changes change-id] cb)))))
       (if-let [m @msg]
         (do (deliver-changed! conn id)
             (persist! conn id)
             ;; recovered here: a change that cannot be sent is rolled
             ;; back, so the view never shows what the server will not get
             (when-let [e (try (send! conn m) nil
                               (catch #?(:clj Exception :cljs :default) e e))]
               (swap! (::state conn) #(-> %
                                          (update :client sync/receive {:type :reject :sub id :change-id change-id})
                                          (update :changes dissoc change-id)))
               (deliver-changed! conn id)
               (persist! conn id)
               (cb {:error {:type :send :message (ex-message e)}})))
         (cb {:result nil}))))))

(defn- retry-later!
  "Run `f` after a delay that doubles each time for `k`, from the first of
   `:retry-ms` up to the second. At most one retry of `k` is pending: an
   answer to a resend that is already superseded, e.g. by a reconnect,
   adds none."
  [conn k f]
  (let [[first-ms max-ms] (::retry-ms conn)
        token (gensym "retry")
        [old new] (swap-vals! (::state conn) update-in [:retry k]
                              (fn [{:keys [ms pending] :as r}]
                                (if pending
                                  r
                                  {:ms (if ms (min max-ms (* 2 ms)) first-ms) :pending token})))]
    (when (and (not (get-in old [:retry k :pending]))
               (= token (get-in new [:retry k :pending])))
      (after-ms (get-in new [:retry k :ms])
                (fn []
                  ;; run only if still pending: a reconnect resends it all
                  (let [[old _] (swap-vals! (::state conn) update :retry
                                            #(if (= token (get-in % [k :pending]))
                                               (update % k dissoc :pending)
                                               %))]
                    (when (= token (get-in old [:retry k :pending]))
                      (f))))))))

(defn- retried!
  "`k` went through: its next retry starts from the first delay again."
  [conn k]
  (swap! (::state conn) update :retry dissoc k))

(defn- send-quietly!
  "Send `msg`; a failure to send, e.g. while disconnected, is left to the
   next retry or reconnect."
  [conn msg]
  (try (send! conn msg) (catch #?(:clj Exception :cljs :default) _ nil)))

(defn- resend-subscribe! [conn id]
  (let [state @(::state conn)]
    (when-let [sub (get-in state [:subs id])]
      (send-quietly! conn (subscribe-msg id sub (held-version state id))))))

(defn- resend-change!
  [conn id change-id]
  (when-let [delta (get-in (client-view/view (:client @(::state conn)) id)
                           [:pending change-id])]
    (send-quietly! conn
                   {:type :change :sub id :change-id change-id :delta delta})))

(defn- resubscribe*!
  [conn cb]
  ;; everything is sent again now: pending retries are dropped (their
  ;; backoff is kept, for the answers to come)
  (swap! (::state conn) update :retry update-vals #(dissoc % :pending))
  (let [state @(::state conn)]
    (doseq [[id sub] (:subs state)]
      (send! conn (subscribe-msg id sub (held-version state id)))
      (doseq [[change-id delta] (:pending (client-view/view (:client state)
                                                            id))]
        (send! conn {:type :change :sub id :change-id change-id :delta delta})))
    (cb {:result (set (keys (:subs state)))})))

(declare receive-answer!)

(defn- receive*!
  [conn {:keys [type sub change-id] :as msg}]
  (if (and (#{:reject :error} type)
           (= :unavailable (get-in msg [:error :type]))
           (contains? (:subs @(::state conn)) sub))
    ;; the server could not read this subscriber's data just now: nothing
    ;; is refused or lost. The replica, its pending changes and the
    ;; callbacks stay as they are, and the subscription or change is sent
    ;; again later.
    (if (= :reject type)
      (retry-later! conn [:change change-id] #(resend-change! conn sub change-id))
      (retry-later! conn [:sub sub] #(resend-subscribe! conn sub)))
    (receive-answer! conn msg)))

(defn- resync?
  "Whether a server message of `type` is to be followed by a `:resync`, given
   whether `subscribe!` still waits for its first answer and whether the
   subscription is stale once the message is applied. Every push that does
   not apply asks, also when the subscription was stale before it: an earlier
   `:resync` may have been answered with an error or not at all. While
   `subscribe!` waits, a push asks for nothing, as the answer is still to
   come; a `:resumed` that leaves the subscription stale always asks."
  {:examples {[:push false true] true
              [:push false false] false
              [:push false nil] false
              [:push true true] false
              [:resumed true true] true
              [:resumed false true] true
              [:resumed true false] false
              [:error false true] false
              [:snapshot false false] false}}
  [type waiting? stale?]
  (boolean (and stale?
                (or (= :resumed type) (and (= :push type) (not waiting?))))))

(defn- receive-answer!
  [conn {:keys [type sub change-id] :as msg}]
  (case type
    (:snapshot :resumed) (retried! conn [:sub sub])
    (:ack :reject) (retried! conn [:change change-id])
    nil)
  (let [[old new] (swap-vals! (::state conn)
                              (fn [state]
                                (if (contains? (:subs state) sub)
                                  (update state :client sync/receive msg)
                                  state)))
        waiting (get-in old [:waiting sub])
        after (client-view/view (:client new) sub)]
    ;; the end of a change
    (when-let [cb (and (#{:ack :reject} type)
                       (get-in old [:changes change-id]))]
      (swap! (::state conn) update :changes dissoc change-id)
      (cb (if (= :reject type) {:error (:error msg)} {:result change-id})))
    (when (contains? (:subs new) sub)
      ;; a push changes only the confirmed state: save it soon, not now
      (if (#{:push :resumed} type) (persist-soon! conn sub) (persist! conn sub))
      (cond
        ;; a push that did not apply, or resumed, but not to what a snapshot
        ;; would give: get one, and answer a waiting subscribe! with it
        (resync? type (some? waiting) (:stale? after))
          (send! conn {:type :resync :sub sub})
        ;; first answer to subscribe!: a snapshot, :resumed, or an error;
        ;; catch-up pushes before :resumed are applied quietly
        (and waiting (#{:snapshot :resumed :error} type))
          (do (swap! (::state conn) update :waiting dissoc sub)
              (if (= :error type)
                (do (swap! (::state conn) forget sub)
                    (persist! conn sub)
                    (waiting {:error (:error msg)}))
                (let [result (current @(::state conn) sub)]
                  (swap! (::state conn) assoc-in [:delivered sub] result)
                  (waiting result))))
        waiting nil
        (= :error type) (when-let [listener (get-in new [:subs sub :listener])]
                          (listener {:error (:error msg)}))
        :else (deliver-changed! conn sub)))))

(defn connect
  "A `Connection`. Its state is held inside it, so the functions here are
   its only way in. Options:
   - `:send`    — fn of one client message; delivers it to the server
                  (required)
   - `:delta`   — `ViewDelta`, the same as the server's (default
                  `sync/replace-delta`)
   - `:replica` — this client's `Replica`, for `:replica` subscriptions
   - `:store`   — a `Store` to keep subscriptions across restarts
   - `:handlers` — `sync.edn` handlers, the same as the registry's
   - `:resolve` — symbol resolution for `:when` predicates when a
                  `:replica` subscription's pattern runs here, the same as
                  the registry's, e.g. `(sandbox/resolver (assoc
                  sandbox/safe-predicates 'slug? slug?))`; default the
                  sandbox's whitelist
   - `:persist-ms` — with a `:store`, how long a subscription's state may
                  wait before a push is saved (default 1000), so that a
                  burst of pushes is written once; pending changes are
                  saved at once. 0 saves every push.
   - `:on-store-error` — fn of a store error (default: ignore)
   - `:retry-ms` — `[first max]` delays, doubling, before sending again a
                  subscription or change the server answered `:unavailable`
                  (it could not read this subscriber's data just then)
                  (default `[500 30000]`). Nothing is rolled back or lost
                  meanwhile."
  [{:keys [send delta replica store on-store-error handlers resolve persist-ms retry-ms]
    :or   {delta sync/replace-delta on-store-error (fn [_]) persist-ms 1000 retry-ms [500 30000]}}]
  (assert (fn? send) "connect needs a :send function")
  ;; `c` is the connection's own state; it never leaves this namespace
  (let [c {::send           send
           ::store          store
           ::on-store-error on-store-error
           ::persist-ms     persist-ms
           ::retry-ms       retry-ms
           ::scheduled      (atom #{})
           ::state          (atom {:client    (sync/client {:delta delta :replica replica :handlers handlers})
                                   :subs      {}     ; id -> {:pattern :mode :scope :listener}
                                   :waiting   {}     ; id -> subscribe! callback
                                   :changes   {}     ; change-id -> change! callback
                                   :delivered {}     ; id -> last result given to the listener
                                   :retry     {}     ; [:sub id] or [:change id] -> {:ms last delay, :pending token}
                                   :run-opts  (cond-> {} resolve (assoc :resolve resolve))})}]
    (reify Connection
      (view [_ id] (view* c id))
      (data [_ id] (data* c id))
      (subscribe! [_ id pattern listener cb] (subscribe*! c id pattern listener cb))
      (subscribe! [_ id pattern opts listener cb] (subscribe*! c id pattern opts listener cb))
      (listen! [_ id listener] (listen*! c id listener))
      (restore! [_ cb] (restore*! c cb))
      (unsubscribe! [_ id cb] (unsubscribe*! c id cb))
      (change! [_ id f cb] (change*! c id f cb))
      (change! [_ id f opts cb] (change*! c id f opts cb))
      (resubscribe! [_ cb] (resubscribe*! c cb))
      (receive! [_ msg] (receive*! c msg)))))
