(ns sg.flybot.pullable.sync.connection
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
   After reconnecting, call `resubscribe!`, which also resends pending
   changes."
  (:require
   [sg.flybot.pullable.sync :as sync]))

(defn connect
  "A connection. Options:
   - `:send`    — fn of one client message; delivers it to the server
                  (required)
   - `:delta`   — `ViewDelta`, the same as the server's (default
                  `sync/replace-delta`)
   - `:replica` — this client's `Replica`, for `:replica` subscriptions"
  [{:keys [send delta replica] :or {delta sync/replace-delta}}]
  (assert (fn? send) "connect needs a :send function")
  {::send  send
   ::state (atom {:client    (sync/client {:delta delta :replica replica})
                  :subs      {}     ; id -> {:pattern :mode :scope :listener}
                  :waiting   {}     ; id -> subscribe! callback
                  :changes   {}     ; change-id -> change! callback
                  :delivered {}})}) ; id -> last result given to the listener

(defn view
  "The pure client's view of subscription `id` (see `sync/view`), or nil."
  [conn id]
  (sync/view (:client @(::state conn)) id))

(defn data
  "Data of `:replica` subscription `id`, pending changes included."
  [conn id]
  (sync/replica-data (:client @(::state conn)) id))

(defn- send! [conn msg]
  ((::send conn) msg))

(defn- subscribe-msg [id {:keys [pattern mode scope]}]
  (cond-> {:type :subscribe :sub id :pattern pattern}
    mode  (assoc :mode mode)
    scope (assoc :scope scope)))

(defn- current
  "The subscription's current result: from the server in `:view` mode, from
   running its pattern on the replica in `:replica` mode."
  [state id]
  (let [c (:client state)
        v (sync/view c id)
        {:keys [pattern mode]} (get-in state [:subs id])]
    (cond
      (nil? v)          nil
      (= :replica mode) (sync/run pattern (sync/replica-data c id))
      :else             {:result (:result v)})))

(defn- deliver-changed!
  "Call the listener when the current result differs from the last one it
   was given."
  [conn id]
  (let [[old new] (swap-vals! (::state conn)
                              (fn [state]
                                (assoc-in state [:delivered id] (current state id))))
        result    (get-in new [:delivered id])]
    (when (not= result (get-in old [:delivered id]))
      (when-let [listener (get-in new [:subs id :listener])]
        (listener result)))))

(defn subscribe!
  "Subscribe `id` to `pattern`. `cb` gets the first result or an error,
   once; `listener` gets every later change.

   `opts`: `{:mode :replica :scope [...]}` for a replica subscription
   (default `:view` mode)."
  ([conn id pattern listener cb]
   (subscribe! conn id pattern {} listener cb))
  ([conn id pattern opts listener cb]
   (let [sub (assoc (select-keys opts [:mode :scope]) :pattern pattern :listener listener)]
     (swap! (::state conn) #(-> %
                                (assoc-in [:subs id] sub)
                                (assoc-in [:waiting id] cb)))
     (send! conn (subscribe-msg id sub)))))

(defn- forget [state id]
  (-> state
      (update :subs dissoc id)
      (update :waiting dissoc id)
      (update :delivered dissoc id)
      (update :client sync/forget id)))

(defn unsubscribe!
  "Stop subscription `id`. `cb` gets `{:result id}` once the message is
   sent."
  [conn id cb]
  (swap! (::state conn) forget id)
  (send! conn {:type :unsubscribe :sub id})
  (cb {:result id}))

(defn change!
  "Edit `:replica` subscription `id`: `f` turns its data (see `data`) into
   the new data, and must be pure. The change shows in the listener at
   once. `cb` gets `{:result change-id}` when the server acks it, or
   `{:error ...}` when it rejects it, which rolls it back. An edit that
   changes nothing calls `cb` with `{:result nil}` right away.

   `opts`: `{:paths [...]}`, where `f` changes the data, so that only they
   are compared (see `sync/change`)."
  ([conn id f cb]
   (change! conn id f {} cb))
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
             (send! conn m))
         (cb {:result nil}))))))

(defn resubscribe!
  "Subscribe every known subscription again, e.g. after reconnecting, and
   resend pending replica changes. Each subscription answers with a fresh
   snapshot, delivered to its listener. `cb` gets `{:result #{ids}}` once
   the messages are sent."
  [conn cb]
  (let [state @(::state conn)]
    (doseq [[id sub] (:subs state)]
      (send! conn (subscribe-msg id sub))
      (doseq [[change-id delta] (:pending (sync/view (:client state) id))]
        (send! conn {:type :change :sub id :change-id change-id :delta delta})))
    (cb {:result (set (keys (:subs state)))})))

(defn receive!
  "Apply a server message. Calls the waiting `subscribe!` or `change!`
   callback or the listener, and sends a `:resync` when a push did not
   apply."
  [conn {:keys [type sub change-id] :as msg}]
  (let [[old new] (swap-vals! (::state conn)
                              (fn [state]
                                (if (contains? (:subs state) sub)
                                  (update state :client sync/receive msg)
                                  state)))
        waiting   (get-in old [:waiting sub])
        before    (sync/view (:client old) sub)
        after     (sync/view (:client new) sub)]
    ;; the end of a change
    (when-let [cb (and (#{:ack :reject} type) (get-in old [:changes change-id]))]
      (swap! (::state conn) update :changes dissoc change-id)
      (cb (if (= :reject type) {:error (:error msg)} {:result change-id})))
    (when (contains? (:subs new) sub)
      (cond
        ;; first answer to subscribe!
        waiting
        (do (swap! (::state conn) update :waiting dissoc sub)
            (if (= :error type)
              (do (swap! (::state conn) forget sub)
                  (waiting {:error (:error msg)}))
              (let [result (current @(::state conn) sub)]
                (swap! (::state conn) assoc-in [:delivered sub] result)
                (waiting result))))

        (and (= :push type) (:stale? after) (not (:stale? before)))
        (send! conn {:type :resync :sub sub})

        (= :error type)
        (when-let [listener (get-in new [:subs sub :listener])]
          (listener {:error (:error msg)}))

        :else
        (deliver-changed! conn sub)))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.sync :as sync])

  ;; an in-memory "transport": the server registry in an atom
  (def db (atom {:posts [{:id 1}]}))
  (def reg (atom (sync/registry)))
  (def outbox (atom []))   ; server -> client, delivered by `flush!`
  (def sent (atom []))     ; every client message
  (defn to-server [msg]
    (swap! sent conj msg)
    (let [[r msgs] (sync/handle @reg msg {:data #(deref db)})]
      (reset! reg r)
      (swap! outbox into msgs)))
  (def conn (connect {:send to-server}))
  (defn flush! []
    (let [msgs @outbox]
      (reset! outbox [])
      (doseq [m msgs] (receive! conn m))))

  (def first-result (atom nil))
  (def changes (atom []))
  (subscribe! conn :posts '{:posts ?posts} #(swap! changes conj %) #(reset! first-result %))
  (flush!)
  @first-result ;=> {:result '{posts [{:id 1}]}}

  ;; the user changes data and notifies; the listener sees the change
  (swap! db update :posts conj {:id 2})
  (defn notify! []
    (let [[r msgs] (sync/notify @reg)]
      (reset! reg r)
      (swap! outbox into msgs)))
  (notify!)
  (flush!)
  (last @changes) ;=> {:result '{posts [{:id 1} {:id 2}]}}

  ;; a push for a version the client does not hold triggers a resync
  (receive! conn {:type :push :sub :posts :base 99 :version 100 :delta {:replace {}}})
  (last @sent) ;=> {:type :resync :sub :posts}
  (flush!)
  (:result (view conn :posts)) ;=> '{posts [{:id 1} {:id 2}]}
  (:stale? (view conn :posts)) ;=> nil

  ;; an invalid pattern fails the subscribe callback and is forgotten
  (def bad (atom nil))
  (subscribe! conn :bad '{:a (? :nope)} (fn [_]) #(reset! bad %))
  (flush!)
  (-> @bad :error :type) ;=> :invalid-pattern
  (view conn :bad) ;=> nil

  ;; resubscribe! after a reconnect
  (def again (atom nil))
  (resubscribe! conn #(reset! again %))
  @again ;=> {:result #{:posts}}

  (def done (atom nil))
  (unsubscribe! conn :posts #(reset! done %))
  @done ;=> {:result :posts}
  (view conn :posts) ;=> nil

  ;;---------------------------------------------------------------------------
  ;; :replica mode through sync.server
  ;;---------------------------------------------------------------------------
  (require '[sg.flybot.pullable.sync.lww :as lww]
           '[sg.flybot.pullable.sync.server :as server])
  (def store (atom {:todos {{:id 1} {:id 1 :text "milk" :done false}}}))
  (def todos-tree (reify
                    clojure.lang.ILookup
                    (valAt [this q] (.valAt this q nil))
                    (valAt [_ q nf] (get-in @store [:todos q] nf))
                    clojure.lang.Seqable
                    (seq [_] (seq (vals (:todos @store))))))
  (def layout {:collections {[:todos] :id}})
  (def to-client (atom []))
  (def srv (server/start
            {:registry (sync/registry {:replica (lww/replica (assoc layout :actor "server"))
                                       :source  {:todos todos-tree}})
             :send     #(swap! to-client conj %)
             :accept   (fn [{:keys [paths after]} cb]
                         (if (some #(= :text (peek %)) paths)
                           (cb {:error {:type :forbidden :message "text is read-only"}})
                           (do (doseq [p paths]
                                 (swap! store assoc-in (into [:todos] (rest p)) (sync/get-path after p nil)))
                               (cb {:result :ok}))))}))
  (def rconn (connect {:send    #(server/receive! srv % {:data {:me {:todos todos-tree}}})
                       :replica (lww/replica (assoc layout :actor "me"))}))
  (defn pump! []
    (let [msgs @to-client]
      (reset! to-client [])
      (doseq [m msgs] (receive! rconn m))))

  (def seen (atom []))
  (def first-todo (atom nil))
  (subscribe! rconn :todos '{:todos ?all} {:mode :replica :scope [:me]}
              #(swap! seen conj %) #(reset! first-todo %))
  (pump!)
  @first-todo ;=> {:result '{all [{:id 1 :text "milk" :done false}]}}

  ;; an accepted change: shown at once, then acked
  (def ok (atom nil))
  (change! rconn :todos #(assoc-in % [:todos {:id 1} :done] true) #(reset! ok %))
  (last @seen) ;=> {:result '{all [{:id 1 :text "milk" :done true}]}}
  @ok ;=> nil
  (pump!)
  (uuid? (:result @ok)) ;=> true
  (get-in @store [:todos {:id 1} :done]) ;=> true

  ;; a rejected change: shown at once, rolled back on reject
  (def no (atom nil))
  (change! rconn :todos #(assoc-in % [:todos {:id 1} :text] "eggs") #(reset! no %))
  (-> (last @seen) :result (get 'all) first :text) ;=> "eggs"
  (pump!)
  (-> @no :error :type) ;=> :forbidden
  (-> (last @seen) :result (get 'all) first :text) ;=> "milk"

  ;; a paths hint compares only where the edit is
  (def hinted (atom nil))
  (change! rconn :todos #(assoc-in % [:todos {:id 1} :done] false) {:paths [[:todos {:id 1}]]} #(reset! hinted %))
  (pump!)
  (uuid? (:result @hinted)) ;=> true
  (get-in @store [:todos {:id 1} :done]) ;=> false

  ;; an edit that changes nothing
  (def same (atom nil))
  (change! rconn :todos identity #(reset! same %))
  @same ;=> {:result nil}

  ;; change! needs a :replica subscription
  (def nope (atom nil))
  (change! conn :posts identity #(reset! nope %))
  (-> @nope :error :type) ;=> :not-replica
  )
