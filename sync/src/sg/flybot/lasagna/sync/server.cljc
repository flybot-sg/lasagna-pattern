(ns sg.flybot.lasagna.sync.server
  "Server wrapper around the pure registry: holds it, runs your accept
   function for `:replica` changes, and sends the resulting messages.

   ```clojure
   (def srv (start {:registry (sync/registry {:replica (lww/replica {...})
                                              :source  #(source-tree)})
                    :send     (fn [msg] (send-to-client! (:sub msg) msg))
                    :accept   (fn [proposal cb]
                                ;; persist (:paths proposal) from (:after proposal)
                                ;; with your own mutations, then:
                                (cb {:result :ok}))}))

   ;; transport: for every client message
   (receive! srv msg {:data (role-tree session)})

   ;; after changing data outside sync
   (notify! srv {:changes [['?_ :posts {:post/id 1}]]})
   ```

   `accept` gets a proposal (see `sync/propose`) and a single callback,
   called once with `{:result ...}` to accept or `{:error ...}` to reject.
   Routing a message to its client by `:sub` is the transport's job, so
   subscription ids must be unique across connections."
  (:require [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.hlc :as hlc]
            sg.flybot.lasagna.sync.message
            [sg.flybot.lasagna.sync.subscription :as subscription]))

(defprotocol Server
  "A running server, made by `start`. It holds the registry; nothing else
   can change it."
  (registry [srv]
    "The current registry, a value.")
  (receive! [srv msg]
            [srv msg opts]
    "Handle a client message. `opts` is `{:data tree :start n?}`. `:data` is
     the subscriber's own data tree, needed for `:subscribe`. `:start` is the
     first version of a new subscription, an integer, e.g. to repeat the
     numbers in a test or a replay; a random one is used when it is left out
     or nil, so that a version held from an earlier subscription is not taken
     for one of the new. It is not used when a subscription is resumed, which
     keeps the version held. A malformed message is answered with a
     `:bad-message` error (see `sync/message-problem`).")
  (resync! [srv pred]
           [srv pred opts]
    "Send fresh snapshots to the subscriptions whose id satisfies `pred`,
     e.g. those of a session whose role changed; see `sync/resync-where`.
     `opts`: `{:data tree-or-fn-of-id}` for subscriptions whose data is not
     a function.")
  (detach! [srv ids]
    "Mark subscriptions `ids` as disconnected now, e.g. when their
     connection closes. They can be resumed until `expire!` removes them.")
  (expire! [srv ttl]
    "Remove subscriptions detached more than `ttl` ms ago. Call it
     periodically.")
  (notify! [srv]
           [srv opts]
    "Tell sync that data changed outside it; see `sync/notify`."))

(defn- swap-step!
  "Swap `state` with `f`, a fn of it returning `[state answer]`. Returns the
   answer."
  [state f]
  (let [answer (volatile! nil)]
    (swap! state (fn [s]
                   (let [[s a] (f s)]
                     (vreset! answer a)
                     s)))
    @answer))

(defn- post
  "Put `messages` in order after those of earlier changes. Returns
   `[state batch]`: the batch is what the caller has to send now, or nil when
   there is nothing to send or another call is sending, which then sends these
   too. `:outbox` is what waits for the call that is sending; there is none
   while nobody sends."
  {:examples {;; nobody is sending: the caller does
              [{:registry 1} [:a :b]] [{:registry 1 :outbox []} [:a :b]]
              [{:registry 1} nil] [{:registry 1} nil]
              [{:registry 1} []] [{:registry 1} nil]
              ;; changed while an earlier change is being sent
              [{:registry 2 :outbox []} [:c]] [{:registry 2 :outbox [:c]} nil]
              [{:registry 3 :outbox [:c]} [:d :e]] [{:registry 3
                                                     :outbox [:c :d :e]} nil]
              [{:registry 3 :outbox [:c]} nil] [{:registry 3 :outbox [:c]}
                                                nil]}}
  [{:keys [outbox] :as state} messages]
  (cond outbox [(assoc state :outbox (into outbox messages)) nil]
        (seq messages) [(assoc state :outbox []) (vec messages)]
        :else [state nil]))

(defn- next-batch
  "What the call that is sending sends next, once its batch is out. Returns
   `[state batch]`: the batch is all that waits, or nil when nothing does, and
   then nobody is sending any more."
  {:examples {[{:registry 2 :outbox [:c :d]}] [{:registry 2 :outbox []} [:c :d]]
              [{:registry 2 :outbox []}] [{:registry 2} nil]}}
  [{:keys [outbox] :as state}]
  (if (seq outbox)
    [(assoc state :outbox []) outbox]
    [(dissoc state :outbox) nil]))

(defn- try-send!
  "Send `msg`. Returns nil, or what `send` threw."
  [send msg]
  (try (send msg)
       nil
       (catch #?(:clj Throwable
                 :cljs :default)
         e
         e)))

(defn- send-batch!
  "Send each message of `batch`, whatever `send` throws on others. Returns
   `thrown` or, where that is nil, the first exception of these."
  [send batch thrown]
  (reduce (fn [thrown msg] (let [e (try-send! send msg)] (or thrown e)))
    thrown
    batch))

(defn- send-all!
  "Send `batch` and then what was posted meanwhile, until nothing waits. Then
   throw the first exception of `send`, if any."
  [state send batch]
  (loop [batch batch
         thrown nil]
    (if batch
      ;; the next is taken only once this one is out
      (let [thrown (send-batch! send batch thrown)]
        (recur (swap-step! state next-batch) thrown))
      (when thrown (throw thrown)))))

(defn- apply!
  "Swap the server's state in `state` with `f` returning
   `[state messages]`, and send the messages in the order of the swaps, see
   `post`. While another call is sending, or this one is made from within
   `send`, that one sends them and this returns at once."
  [state send f]
  (when-let [batch (swap-step! state
                               (fn [s]
                                 (let [[s messages] (f s)] (post s messages))))]
    (send-all! state send batch)))

(defn- with-registry
  "The server's state with its registry changed by `f`, a fn of the registry
   returning `[registry messages]`. Returns `[state messages]`."
  {:examples {[{:registry 1 :running {} :claims 0} (fn [r] [(inc r) [:m]])]
                [{:registry 2 :running {} :claims 0} [:m]]
              [{:registry 1 :running {[:s :c1] 1} :claims 1} (fn [r] [r nil])]
                [{:registry 1 :running {[:s :c1] 1} :claims 1} nil]}}
  [state f]
  (let [[r ms] (f (:registry state))] [(assoc state :registry r) ms]))

(defn- claim-change
  "Put `change`, `[sub change-id]`, in progress. Returns `[state claim]`: the
   claim is a number of its own, to release it with, or nil when the change
   is in progress already."
  {:examples
     {[{:running {} :claims 0} [:s :c1]] [{:running {[:s :c1] 1} :claims 1} 1]
      ;; resent while its accept is still running
      [{:running {[:s :c1] 1} :claims 1} [:s :c1]] [{:running {[:s :c1] 1}
                                                     :claims 1} nil]
      ;; another change-id, another subscription
      [{:running {[:s :c1] 1} :claims 1} [:s :c2]]
        [{:running {[:s :c1] 1 [:s :c2] 2} :claims 2} 2]
      [{:running {[:s :c1] 1} :claims 1} [:t :c1]]
        [{:running {[:s :c1] 1 [:t :c1] 2} :claims 2} 2]
      ;; resent after it was released
      [{:running {} :claims 1} [:s :c1]] [{:running {[:s :c1] 2} :claims 2} 2]}}
  [{:keys [running claims] :as state} change]
  (if (contains? running change)
    [state nil]
    (let [claim (inc claims)]
      [(assoc state
         :claims claim
         :running (assoc running change claim)) claim])))

(defn- claim!
  "Claim `change` in `state`, see `claim-change`. Returns the claim or nil."
  [state change]
  (let [claimed (volatile! nil)]
    (swap! state (fn [s]
                   (let [[s claim] (claim-change s change)]
                     (vreset! claimed claim)
                     s)))
    @claimed))

(defn- release-change
  "The state with `change` no longer in progress, if `claim` is what holds it:
   one claimed again since then stays."
  {:examples {[{:running {[:s :c1] 1 [:s :c2] 2} :claims 2} [:s :c1] 1]
                {:running {[:s :c2] 2} :claims 2}
              [{:running {[:s :c1] 2} :claims 2} [:s :c1] 1]
                {:running {[:s :c1] 2} :claims 2}
              [{:running {} :claims 1} [:s :c1] 1] {:running {} :claims 1}}}
  [state change claim]
  (cond-> state
    (= claim (get-in state [:running change])) (update :running dissoc change)))

(defn- release-on-throw!
  "Call `f`. When it throws, `change` is no longer in progress."
  [state change claim f]
  (let [returned (volatile! false)]
    (try (let [v (f)]
           (vreset! returned true)
           v)
         (finally (when-not @returned
                    (swap! state release-change change claim))))))

(defn- proposal-step
  "What is to be done with a proposed change, the result of `sync/propose`:
   `:reject` it, `:commit` it without asking when it alters nothing, or ask
   `:accept`."
  {:examples {[{:error {:type :forbidden}}] :reject
              [{:proposal {:paths []}}] :commit
              [{:proposal {:paths [[:a]]}}] :accept}}
  [{:keys [proposal error]}]
  (cond error :reject
        (empty? (:paths proposal)) :commit
        :else :accept))

(defn- run-change!
  "Check the claimed change `msg` against the canonical state and do what
   `proposal-step` says. Its answer releases it in the same swap, before the
   messages are sent: one resent earlier is answered by them, one resent
   later is checked against the state that has the answer."
  [state send accept msg claim]
  (let [{:keys [sub change-id]} msg
        change [sub change-id]
        settle! (fn [f]
                  (apply! state
                          send
                          #(with-registry (release-change % change claim) f)))
        {:keys [proposal error] :as proposed}
          (sg.flybot.lasagna.sync/propose (:registry @state) sub msg)]
    (case (proposal-step proposed)
      :reject (settle! #(sg.flybot.lasagna.sync/reject %
                                                       {:sub sub
                                                        :change-id change-id}
                                                       error))
      :commit (settle! #(sg.flybot.lasagna.sync/commit % proposal))
      :accept (accept
                proposal
                (fn [{:keys [error]}]
                  (release-on-throw!
                    state
                    change
                    claim
                    (fn []
                      (settle!
                        (if error
                          #(sg.flybot.lasagna.sync/reject % proposal error)
                          #(sg.flybot.lasagna.sync/commit % proposal))))))))))

(defn- receive-change!
  "Handle the change `msg`, unless it is in progress already: then the answer
   of the running one answers it too. `read-first!` is called with its
   subscription before it is checked."
  [state send accept read-first! msg]
  (let [change [(:sub msg) (:change-id msg)]]
    (when-let [claim (claim! state change)]
      (release-on-throw! state
                         change
                         claim
                         (fn []
                           (read-first! (:sub msg))
                           (run-change! state send accept msg claim))))))

(defn- start-at
  "The first version of a new subscription for `r`, a number from 0 up to but
   not including 1: an integer from 0 up to but not including 2^52, which
   leaves room to count on exactly, in ClojureScript too."
  {:examples
     {[0.0] 0 [0.5] 2251799813685248 [0.9999999999999999] 4503599627370495}}
  [r]
  (long (* r 4503599627370496)))

(defn- new-start
  "A random first version for a new subscription, see `start-at`."
  []
  (start-at (rand)))

(defn- with-start
  "The `opts` of `receive!` with the `:start` to use: the caller's own, or
   `drawn` where there is none."
  {:examples {[{:data {:a 1}} 5] {:data {:a 1} :start 5}
              [{:data {:a 1} :start 7} 5] {:data {:a 1} :start 7}
              [{:start 0} 5] {:start 0}
              [{:start nil} 5] {:start 5}
              [{} 5] {:start 5}
              [nil 5] {:start 5}}}
  [opts drawn]
  (update opts :start (fnil identity drawn)))

(defn start
  "A `Server`. Options:
   - `:registry` — a `sync/registry` (required)
   - `:send`     — fn of one server message (required). It is called for one
                   message at a time, in the order in which the registry was
                   changed: all messages of one change before any of the
                   next. A call that changes the registry while another is
                   sending, or from within `:send`, leaves its messages to
                   the one that is sending and returns without waiting for
                   them. An exception it throws does not stop later
                   messages: the first one goes to the caller that was
                   sending, once all that wait are sent.
   - `:accept`   — fn of `[proposal cb]` for `:replica` changes (default:
                   accept everything). It must call `cb`; an exception it
                   throws goes to the caller of `receive!`. While it runs for
                   a change, the same change (same subscription and
                   change-id) received again is not handed to it: its one
                   answer answers both. Once it has answered or thrown, a
                   change resent is handled anew."
  [{:keys [registry send accept] :or {accept (fn [_ cb] (cb {:result :ok}))}}]
  (assert (fn? send) "start needs a :send function")
  (let [;; :running is the changes in progress, {[sub change-id] claim};
        ;; while messages are being sent, :outbox is those that wait
        state (atom {:registry registry :running {} :claims 0})
        apply! (fn [f]
                 (sg.flybot.lasagna.sync.server/apply! state
                                                       send
                                                       #(with-registry % f)))
        ;; before a change is answered: read what the source could not be
        ;; read at before, where the change's subscription reads
        read-first!
          (fn [sub]
            (when (sg.flybot.lasagna.sync.subscription/unread? (:registry
                                                                 @state)
                                                               sub)
              (apply! (fn [r] (sg.flybot.lasagna.sync/read-unread r sub)))))]
    (reify
      Server
        (registry [_] (:registry @state))
        (receive! [this msg] (receive! this msg {}))
        (receive! [_ msg opts]
          (let [refusal (sg.flybot.lasagna.sync.message/refusal msg :reject)]
            (cond refusal (do (when (= :reject (:type refusal))
                                (read-first! (:sub refusal)))
                              ;; in order too: after what was just read
                              (apply! (fn [r] [r [refusal]])))
                  (not= :change (:type msg))
                    ;; drawn once, out here: the swap may be retried
                    (let [opts (with-start opts (new-start))]
                      (apply! #(sg.flybot.lasagna.sync/handle % msg opts)))
                  ;; the accept step; a change is checked against the canonical
                  ;; state
                  :else (receive-change! state send accept read-first! msg))))
        (resync! [this pred] (resync! this pred {}))
        (resync! [_ pred opts]
          (apply! #(sg.flybot.lasagna.sync/resync-where % pred opts)))
        (detach! [_ ids]
          (let [now (sg.flybot.lasagna.sync.hlc/now-ms)]
            (:registry (swap! state update
                         :registry
                         #(reduce (fn [r id]
                                    (sg.flybot.lasagna.sync.subscription/detach
                                      r
                                      id
                                      now))
                            %
                            ids)))))
        (expire! [_ ttl]
          (:registry (swap! state update
                       :registry
                       sg.flybot.lasagna.sync.subscription/expire
                       (sg.flybot.lasagna.sync.hlc/now-ms)
                       ttl)))
        (notify! [this] (notify! this {}))
        (notify! [_ opts] (apply! #(sg.flybot.lasagna.sync/notify % opts))))))
