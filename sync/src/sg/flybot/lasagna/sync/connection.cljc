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
  (subscribe! [conn id pattern listener cb]
              [conn id pattern opts listener cb]
    "Subscribe `id` to `pattern`. `cb` gets the first result or an error,
     once; `listener` gets every later change, and an error; once the error
     has ended it gets the result again, also when that is as before. An
     `:unavailable` error is not passed on: the subscription is sent again,
     with backoff, and what the client holds stays.

     When the first answer is a `:match-failure`, `cb` gets that error and
     the subscription stays: once the pattern matches, `listener` gets the
     result and every later change, and `resubscribe!` sends it again. Any
     other error as the first answer ends the subscription.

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
     sent, or `{:error {:type :send}}` when `:send` throws on it: the
     subscription is gone from the connection all the same.")
  (change! [conn id f cb]
           [conn id f opts cb]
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

     An edit that cannot be made calls `cb` with an error right away, and
     nothing is applied, kept pending or sent: `:type` `:not-replica` when
     `id` is not a `:replica` subscription, `:no-snapshot` when its first
     snapshot has not come yet, so that there is no data to edit.

     `opts`: `{:paths [...]}`, where `f` changes the data, so that only they
     are compared (see `sync/change`).")
  (resubscribe! [conn cb]
    "Subscribe every known subscription again, e.g. after reconnecting, and
     resend pending replica changes. Each subscription answers with a fresh
     snapshot, delivered to its listener. `cb` gets `{:result #{ids}}` once
     the messages are sent.

     A message that `:send` throws on does not stop the others: what it was
     for is kept, and sent again by the next `resubscribe!`. The pending
     changes of a subscription that could not be sent wait with it. `cb`
     then gets `{:error {:type :send}}`, of the first such message, once all
     the others are sent.")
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

(defn- store-error
  "The error that `:on-store-error` is given for `e`, which a store threw in
   place of answering with an error: of `:type` `:store`, whatever was thrown."
  {:examples {[(ex-info "disk full" {})] {:type :store :message "disk full"}
              [(ex-info "" {})] {:type :store :message ""}
              [(ex-info "No EDN handler for java.time.Instant"
                        {:type :no-edn-handler
                         :value-type "java.time.Instant"})]
                {:type :store :message "No EDN handler for java.time.Instant"}}}
  [e]
  {:type :store :message (ex-message e)})

(defn- after-throw
  "What is to be done with an exception that came out of a store's operation,
   given how far `:on-store-error` came in it: nil when it was not called,
   `:called` when it did not return, `:returned` when it did. `:report` it, as
   the store's failure that nobody was told of; `:rethrow` it, as the handler's
   own, which is the caller's; or `:ignore` it, as the failure was told."
  {:examples {[nil] :report [:called] :rethrow [:returned] :ignore}}
  [handler]
  (case handler
    nil :report
    :called :rethrow
    :returned :ignore))

(defn- persist!
  "Save subscription `id` to the store, or remove it when it is gone. A store
   that fails, whether it answers with an error or throws, e.g. on a value it
   cannot write, is told to `:on-store-error` once, and the caller goes on.
   What `:on-store-error` itself throws is not caught (see `after-throw`)."
  [conn id]
  (when-let [store (::store conn)]
    (let [state @(::state conn)
          sub (get-in state [:subs id])
          on-store-error (::on-store-error conn)
          handler (atom nil)
          done (fn [{:keys [error]}]
                 (when error
                   ;; stays :called when the handler throws
                   (reset! handler :called)
                   (on-store-error error)
                   (reset! handler :returned)))]
      (try (if sub
             (sync/save-item store
                             id
                             {:sub (select-keys sub [:pattern :mode :scope])
                              :view (client-view/view (:client state) id)}
                             done)
             (sync/remove-item store id done))
           (catch #?(:clj Exception
                     :cljs :default)
             e
             (case (after-throw @handler)
               :report (on-store-error (store-error e))
               :rethrow (throw e)
               :ignore nil))))))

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

(defn- has-result?
  "Whether the client's view `v` of a subscription of `mode` has what a result
   is made of: its `:state` in `:replica` mode, else its `:result`. A view
   without it holds only an error or a stale mark, from before the first
   snapshot."
  {:examples {[nil nil] false
              [nil {:version 1 :result {}}] true
              [:view {:version 1 :result {} :error {:type :e}}] true
              [nil {:error {:type :match-failure}}] false
              [nil {:stale? true}] false
              [:replica {:mode :replica :version 1 :state {}}] true
              [:replica {:error {:type :match-failure}}] false}}
  [mode v]
  (contains? v (if (= :replica mode) :state :result)))

(defn- current
  "The subscription's current result: from the server in `:view` mode, from
   running its pattern on the replica in `:replica` mode. Nil while there is
   none (see `has-result?`)."
  [state id]
  (let [c (:client state)
        v (client-view/view c id)
        {:keys [pattern mode]} (get-in state [:subs id])]
    (cond (not (has-result? mode v)) nil
          (= :replica mode)
            (evaluation/run pattern (sync/replica-data c id) (:run-opts state))
          :else {:result (:result v)})))

(defn- next-delivered
  "What the listener is to have been given last, where that was `delivered`
   before and the current result is `result`: `result`, but for an error it
   was given (see `after-error`) that still stands over an equal result, which
   stays. `error` is the one the client's view holds now, or nil."
  {:examples {[{:result 1} {:result 2} nil] {:result 2}
              [{:result 1} {:result 1} nil] {:result 1}
              [nil {:result 1} nil] {:result 1}
              [{:error {:type :e} :over {:result 1}} {:result 1} nil] {:result
                                                                         1}
              [{:error {:type :e} :over {:result 1}} {:result 1} {:type :e}]
                {:error {:type :e} :over {:result 1}}
              [{:error {:type :e} :over {:result 1}} {:result 2} {:type :e}]
                {:result 2}}}
  [delivered result error]
  (if (and (some? error)
           (contains? delivered :over)
           (value/same-value? result (:over delivered)))
    delivered
    result))

(defn- deliver-changed!
  "Call the listener when the current result differs from the last one it
   was given (`sync/same-value?`: byte arrays by their bytes). An error it was
   given in between counts as a change once it no longer stands: the result is
   then given again, also when it equals the one before the error."
  [conn id]
  (let [[old new] (swap-vals! (::state conn)
                              (fn [state]
                                (update-in state
                                           [:delivered id]
                                           next-delivered
                                           (current state id)
                                           (:error (client-view/view (:client
                                                                       state)
                                                                     id)))))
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

(defn- send-error
  "The error that a callback is given for `e`, which `:send` threw: of `:type`
   `:send`, whatever was thrown."
  {:examples {[(ex-info "No handler" {})] {:type :send :message "No handler"}
              [(ex-info "" {})] {:type :send :message ""}
              [(ex-info "Disconnected" {:type :closed})]
                {:type :send :message "Disconnected"}}}
  [e]
  {:type :send :message (ex-message e)})

(defn- try-send!
  "Send `msg`. Nil, or the error when it could not be sent (see
   `send-error`)."
  [conn msg]
  (try (send! conn msg)
       nil
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (send-error e))))

(defn- send-answer
  "What a callback is given once its messages were tried: `result` when all
   were sent, else the first of `errors`."
  {:examples {[#{:a :b} []] {:result #{:a :b}}
              [#{} []] {:result #{}}
              [:a [nil]] {:result :a}
              [#{:bad :good} [{:type :send :message "No handler"}]]
                {:error {:type :send :message "No handler"}}
              [#{:a :b}
               [{:type :send :message "one"} {:type :send :message "two"}]]
                {:error {:type :send :message "one"}}}}
  [result errors]
  (if-let [error (first (remove nil? errors))]
    {:error error}
    {:result result}))

(defn- unsubscribe*!
  [conn id cb]
  (swap! (::state conn) forget id)
  (persist! conn id)
  (cb (send-answer id [(try-send! conn {:type :unsubscribe :sub id})])))

(defn- change-refusal
  "Why subscription `id` cannot be edited, as an error, or nil when it can:
   given the `mode` it was subscribed with and the client's view `v` of it.
   Only a snapshot gives a view its `:state`. Without one there is nothing to
   edit, also when the view has a stale mark from an early push, or the result
   of an earlier `:view` subscription by the same id."
  {:examples
     {[:s :replica {:mode :replica :version 1 :state {} :pending {}}] nil
      [:s :replica
       {:mode :replica :version 1 :state {} :pending {} :stale? true}]
        nil
      [:s :replica nil] {:type :no-snapshot
                         :message "Subscription :s has no snapshot yet"}
      [:s :replica {:stale? true}]
        {:type :no-snapshot :message "Subscription :s has no snapshot yet"}
      [[:user 1] :replica {:version 1 :result {:posts []}}]
        {:type :no-snapshot
         :message "Subscription [:user 1] has no snapshot yet"}
      [:s nil {:version 1 :result {}}]
        {:type :not-replica
         :message "Subscription :s is not a :replica subscription"}
      [:s nil nil] {:type :not-replica
                    :message "Subscription :s is not a :replica subscription"}}}
  [id mode v]
  (cond (not= :replica mode) {:type :not-replica
                              :message (str "Subscription "
                                            (pr-str id)
                                            " is not a :replica subscription")}
        (not (contains? v :state))
          {:type :no-snapshot
           :message (str "Subscription " (pr-str id) " has no snapshot yet")}
        :else nil))

(defn- with-change
  "The connection's `state` after an edit, and what is to be done, given what
   `sync/change` answered: `[state {:send message}]`, with `cb` kept for the
   server's answer, or `[state {:answer result}]`, for `cb` at once, when the
   edit changed nothing."
  {:examples {[{:client {:n 1} :changes {}} :c1 :cb
               [{:n 2} {:type :change :change-id :c1}]]
                [{:client {:n 2} :changes {:c1 :cb}}
                 {:send {:type :change :change-id :c1}}]
              [{:client {:n 1} :changes {}} :c1 :cb [{:n 1} nil]]
                [{:client {:n 1} :changes {}} {:answer {:result nil}}]}}
  [state change-id cb [client msg]]
  (let [state (assoc state :client client)]
    (if msg
      [(assoc-in state [:changes change-id] cb) {:send msg}]
      [state {:answer {:result nil}}])))

(defn- edited
  "The connection's `state` after `f` edits subscription `id`, and what is to
   be done, as `with-change` answers it. An edit that is refused (see
   `change-refusal`) changes nothing, does not call `f`, and has the error as
   its `:answer`."
  {:examples
     {[{:client {:sg.flybot.lasagna.sync/views {}}
        :subs {:s {:mode :replica}}
        :changes {}} :s :c1 identity nil :cb]
        [{:client {:sg.flybot.lasagna.sync/views {}}
          :subs {:s {:mode :replica}}
          :changes {}}
         {:answer {:error {:type :no-snapshot
                           :message "Subscription :s has no snapshot yet"}}}]
      [{:client {:sg.flybot.lasagna.sync/views {}} :subs {} :changes {}} :s :c1
       identity nil :cb]
        [{:client {:sg.flybot.lasagna.sync/views {}} :subs {} :changes {}}
         {:answer {:error
                     {:type :not-replica
                      :message
                        "Subscription :s is not a :replica subscription"}}}]}}
  [state id change-id f paths cb]
  (let [c (:client state)]
    (if-let [error (change-refusal id
                                   (get-in state [:subs id :mode])
                                   (client-view/view c id))]
      [state {:answer {:error error}}]
      (with-change
        state
        change-id
        cb
        (sync/change c id change-id (f (sync/replica-data c id)) paths)))))

(defn- change*!
  ([conn id f cb] (change*! conn id f {} cb))
  ([conn id f {:keys [paths]} cb]
   (let [change-id (random-uuid)
         outcome (volatile! nil)]
     (swap! (::state conn) (fn [state]
                             (let [[state' o]
                                     (edited state id change-id f paths cb)]
                               (vreset! outcome o)
                               state')))
     (if-let [m (:send @outcome)]
       (do (deliver-changed! conn id)
           (persist! conn id)
           ;; recovered here: a change that cannot be sent is rolled
           ;; back, so the view never shows what the server will not get
           (when-let [e (try (send! conn m)
                             nil
                             (catch #?(:clj Exception
                                       :cljs :default)
                               e
                               e))]
             (swap! (::state conn) #(-> %
                                        (update :client
                                                sync/receive
                                                {:type :reject
                                                 :sub id
                                                 :change-id change-id})
                                        (update :changes dissoc change-id)))
             (deliver-changed! conn id)
             (persist! conn id)
             (cb {:error {:type :send :message (ex-message e)}})))
       (cb (:answer @outcome))))))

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

(defn- resubscribe-msgs
  "The messages that send subscription `id` again, given its `sub`, the
   `version` held, or nil, and its `pending` changes, `{change-id delta}`:
   `:subscribe`, and `:changes`, which are only to be sent once that is, as
   the server could refuse changes to a subscription it does not know."
  {:examples {[:s {:pattern {}} nil nil]
                {:subscribe {:type :subscribe :sub :s :pattern {} :retry true}
                 :changes []}
              [:s {:pattern {} :mode :replica :scope [:member]} 7 {:c1 {:x 1}}]
                {:subscribe {:type :subscribe
                             :sub :s
                             :pattern {}
                             :retry true
                             :mode :replica
                             :scope [:member]
                             :version 7}
                 :changes
                   [{:type :change :sub :s :change-id :c1 :delta {:x 1}}]}}}
  [id sub version pending]
  {:subscribe (subscribe-msg id sub version)
   :changes (mapv (fn [[change-id delta]]
                    {:type :change :sub id :change-id change-id :delta delta})
              pending)})

(defn- send-subscription!
  "Send the messages of one subscription (see `resubscribe-msgs`), and answer
   the errors of those that could not be sent."
  [conn {:keys [subscribe changes]}]
  (if-let [error (try-send! conn subscribe)]
    [error]
    (into [] (keep #(try-send! conn %)) changes)))

(defn- resubscribe*!
  [conn cb]
  ;; everything is sent again now: pending retries are dropped (their
  ;; backoff is kept, for the answers to come)
  (swap! (::state conn) update :retry update-vals #(dissoc % :pending))
  (let [{:keys [subs client] :as state} @(::state conn)
        errors (into []
                     (mapcat (fn [[id sub]]
                               (send-subscription!
                                 conn
                                 (resubscribe-msgs
                                   id
                                   sub
                                   (held-version state id)
                                   (:pending (client-view/view client id))))))
                     subs)]
    (cb (send-answer (set (keys subs)) errors))))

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

(defn- after-error
  "What the listener was last given, once it is given the server's `error`,
   where that was `delivered` before: the error, and as `:over` the last
   result given before it, also when another error came in between."
  {:examples {[{:result 1} {:type :e}] {:error {:type :e} :over {:result 1}}
              [nil {:type :e}] {:error {:type :e} :over nil}
              [{:error {:type :e} :over {:result 1}} {:type :f}]
                {:error {:type :f} :over {:result 1}}}}
  [delivered error]
  {:error error
   :over (if (contains? delivered :over) (:over delivered) delivered)})

(defn- deliver-error!
  "Call the listener of subscription `id` with the server's `error`, and
   record that it was given it (see `after-error`)."
  [conn id error]
  (let [state (swap! (::state conn) (fn [state]
                                      (cond-> state
                                        (contains? (:subs state) id)
                                          (update-in [:delivered id]
                                                     after-error
                                                     error))))]
    (when-let [listener (get-in state [:subs id :listener])]
      (listener {:error error}))))

(defn- with-first-error
  "The connection's `state` once the first answer to subscription `id` is the
   server's `error`. After a `:match-failure` the server keeps the
   subscription and sends its snapshot once it matches: it stays, no longer
   waiting, with the error as what was last told of it (see `after-error`).
   Any other error ends it."
  {:examples {[{:client {:sg.flybot.lasagna.sync/views {}}
                :subs {:s {:pattern {}}}
                :waiting {:s :cb}
                :delivered {}} :s {:type :match-failure}]
                {:client {:sg.flybot.lasagna.sync/views {}}
                 :subs {:s {:pattern {}}}
                 :waiting {}
                 :delivered {:s {:error {:type :match-failure} :over nil}}}
              [{:client {:sg.flybot.lasagna.sync/views {}}
                :subs {:s {:pattern {}}}
                :waiting {:s :cb}
                :delivered {:s {:result 1}}} :s {:type :match-failure}]
                {:client {:sg.flybot.lasagna.sync/views {}}
                 :subs {:s {:pattern {}}}
                 :waiting {}
                 :delivered {:s {:error {:type :match-failure}
                                 :over {:result 1}}}}
              [{:client {:sg.flybot.lasagna.sync/views {:s {:error {:type :e}}}}
                :subs {:s {:pattern {}}}
                :waiting {:s :cb}
                :delivered {}} :s {:type :e}]
                {:client {:sg.flybot.lasagna.sync/views {}}
                 :subs {}
                 :waiting {}
                 :delivered {}}}}
  [state id error]
  (if (= :match-failure (:type error))
    (-> state
        (update :waiting dissoc id)
        (update-in [:delivered id] after-error error))
    (forget state id)))

(defn- deliver-first-error!
  "Call `cb`, which waits for the first answer to subscription `id`, with the
   server's `error`, and keep or end the subscription (see
   `with-first-error`)."
  [conn id error cb]
  (let [state (swap! (::state conn) with-first-error id error)]
    (when-not (contains? (:subs state) id) (persist! conn id))
    (cb {:error error})))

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
        ;; first answer to subscribe!: an error, a snapshot or :resumed;
        ;; catch-up pushes before :resumed are applied quietly
        (and waiting (= :error type))
          (deliver-first-error! conn sub (:error msg) waiting)
        (and waiting (#{:snapshot :resumed} type))
          (do (swap! (::state conn) update :waiting dissoc sub)
              (let [result (current @(::state conn) sub)]
                (swap! (::state conn) assoc-in [:delivered sub] result)
                (waiting result)))
        waiting nil
        (= :error type) (deliver-error! conn sub (:error msg))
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
   - `:on-store-error` — fn of a store error (default: ignore). A store that
                  cannot save a subscription's state, from an I/O failure or
                  because it cannot write a value, never makes `subscribe!`,
                  `change!` or `receive!` throw: the error comes here, and
                  they go on as without a store. A change is still sent, and
                  stays pending until the server answers.
   - `:retry-ms` — `[first max]` delays, doubling, before sending again a
                  subscription or change the server answered `:unavailable`
                  (it could not read this subscriber's data just then)
                  (default `[500 30000]`). Nothing is rolled back or lost
                  meanwhile."
  [{:keys [send delta replica store on-store-error handlers resolve persist-ms
           retry-ms]
    :or {delta sync/replace-delta
         on-store-error (fn [_])
         persist-ms 1000
         retry-ms [500 30000]}}]
  (assert (fn? send) "connect needs a :send function")
  ;; `c` is the connection's own state; it never leaves this namespace
  (let [c {::send send
           ::store store
           ::on-store-error on-store-error
           ::persist-ms persist-ms
           ::retry-ms retry-ms
           ::scheduled (atom #{})
           ::state (atom {:client (sync/client {:delta delta
                                                :replica replica
                                                :handlers handlers})
                          :subs {} ; id -> {:pattern :mode :scope :listener}
                          :waiting {} ; id -> subscribe! callback
                          :changes {} ; change-id -> change! callback
                          :delivered {} ; id -> last result given to the listener
                          :retry {} ; [:sub id] or [:change id] -> {:ms last delay, :pending token}
                          :run-opts (cond-> {}
                                      resolve (assoc :resolve resolve))})}]
    (reify
      Connection
        (view [_ id] (view* c id))
        (data [_ id] (data* c id))
        (subscribe! [_ id pattern listener cb]
          (subscribe*! c id pattern listener cb))
        (subscribe! [_ id pattern opts listener cb]
          (subscribe*! c id pattern opts listener cb))
        (listen! [_ id listener] (listen*! c id listener))
        (restore! [_ cb] (restore*! c cb))
        (unsubscribe! [_ id cb] (unsubscribe*! c id cb))
        (change! [_ id f cb] (change*! c id f cb))
        (change! [_ id f opts cb] (change*! c id f opts cb))
        (resubscribe! [_ cb] (resubscribe*! c cb))
        (receive! [_ msg] (receive*! c msg)))))
