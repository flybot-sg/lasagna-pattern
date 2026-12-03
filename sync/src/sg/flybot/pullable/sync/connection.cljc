(ns sg.flybot.pullable.sync.connection
  "Async client for `:view` subscriptions, with callbacks.

   Wraps the pure `sync/client` in a connection that sends client messages
   through a user-supplied `:send` function and takes server messages
   through `receive!`. Moving messages is the transport's job.

   Callbacks:
   - Every operation takes a single callback as its last argument, called
     exactly once with `{:result ...}` or `{:error {:type :message}}`.
   - A subscription's `listener` is called with `{:result ...}` or
     `{:error ...}` every time its view changes after the first snapshot.

   ```clojure
   (def conn (connect {:send #(ws-send! socket %)}))
   ;; transport: (receive! conn msg) for every server message

   (subscribe! conn :posts '{:posts ?posts}
               (fn [{:keys [result error]}] ...)   ; listener
               (fn [{:keys [result error]}] ...))  ; first snapshot, once
   ```

   A push that does not apply to the version held triggers a `:resync`
   automatically. After reconnecting, call `resubscribe!`."
  (:require
   [sg.flybot.pullable.sync :as sync]))

(defn connect
  "A connection. Options:
   - `:send`  — fn of one client message; delivers it to the server (required)
   - `:delta` — `ViewDelta`, the same as the server's (default
                `sync/replace-delta`)"
  [{:keys [send delta] :or {delta sync/replace-delta}}]
  (assert (fn? send) "connect needs a :send function")
  {::send  send
   ::state (atom {:client    (sync/client {:delta delta})
                  :patterns  {}
                  :listeners {}
                  :pending   {}})})

(defn view
  "Current `{:version :result}` of subscription `id`, or nil."
  [conn id]
  (sync/view (:client @(::state conn)) id))

(defn- send! [conn msg]
  ((::send conn) msg))

(defn subscribe!
  "Subscribe `id` to `pattern`. `cb` gets the first snapshot or an error,
   once; `listener` gets every later change."
  [conn id pattern listener cb]
  (swap! (::state conn) #(-> %
                             (assoc-in [:patterns id] pattern)
                             (assoc-in [:listeners id] listener)
                             (assoc-in [:pending id] cb)))
  (send! conn {:type :subscribe :sub id :pattern pattern}))

(defn- forget [state id]
  (-> state
      (update :patterns dissoc id)
      (update :listeners dissoc id)
      (update :pending dissoc id)
      (update :client sync/forget id)))

(defn unsubscribe!
  "Stop subscription `id`. `cb` gets `{:result id}` once the message is
   sent."
  [conn id cb]
  (swap! (::state conn) forget id)
  (send! conn {:type :unsubscribe :sub id})
  (cb {:result id}))

(defn resubscribe!
  "Subscribe every known subscription again, e.g. after reconnecting. Each
   answers with a fresh snapshot, delivered to its listener. `cb` gets
   `{:result #{ids}}` once the messages are sent."
  [conn cb]
  (let [patterns (:patterns @(::state conn))]
    (doseq [[id pattern] patterns]
      (send! conn {:type :subscribe :sub id :pattern pattern}))
    (cb {:result (set (keys patterns))})))

(defn receive!
  "Apply a server message. Calls the subscription's pending callback or
   listener, and sends a `:resync` when a push did not apply."
  [conn {:keys [type sub] :as msg}]
  (let [[old new] (swap-vals! (::state conn)
                              (fn [state]
                                (if (contains? (:patterns state) sub)
                                  (update state :client sync/receive msg)
                                  state)))
        known?    (contains? (:patterns new) sub)
        pending   (get-in old [:pending sub])
        listener  (get-in new [:listeners sub])
        before    (sync/view (:client old) sub)
        after     (sync/view (:client new) sub)]
    (when known?
      (cond
        ;; first answer to subscribe!
        pending
        (do (swap! (::state conn) update :pending dissoc sub)
            (if (= :error type)
              (do (swap! (::state conn) forget sub)
                  (pending {:error (:error msg)}))
              (pending {:result (:result after)})))

        (and (= :push type) (:stale? after) (not (:stale? before)))
        (send! conn {:type :resync :sub sub})

        (= :error type)
        (listener {:error (:error msg)})

        ;; versions restart with the server, so compare results too
        (or (not= (:version before) (:version after))
            (not= (:result before) (:result after)))
        (listener {:result (:result after)})))))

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
  )
