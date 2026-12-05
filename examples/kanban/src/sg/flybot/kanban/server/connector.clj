(ns sg.flybot.kanban.server.connector
  "Connectors mirror a project's cards to an external tracker, such as
   GitHub issues (DESIGN.md §9). The database stays the source of truth: a
   connector can be added, removed or replaced, and nothing is lost.

   A running connector is a sync client in the server's process (over
   `connector.local`), with its own replica of its project. Its writes go
   through the sync server's accept function, as a browser's do, in the
   connector's tree (`sync/connector-tree`): it creates cards in its
   project and changes only the attributes it mirrors.

   - Inbound: an external item (from a webhook or a reconcile) creates a
     card and a link the first time; later, the fields it changed are
     changed on the card. An item no newer than the last one seen is
     dropped, and a field equal to what the link says we wrote is our own
     write coming back.
   - Outbound: when a linked card's mirrored fields differ from what the
     external item has (`:link/synced`), they are written out with
     `outbound!`.
   - Reconcile: on start and every few minutes, the items changed since
     the last reconcile go through inbound, then every linked card through
     outbound. This catches missed webhooks, downtime and failed writes.

   Links are the connector's own bookkeeping, written to Datahike directly.
   Each connector's work runs on its own thread, one step at a time."
  (:require
   [com.brunobonacci.mulog :as mu]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.connector.local :as local]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww])
  (:import
   [java.util.concurrent Executors ScheduledExecutorService TimeUnit]))

(defprotocol Connector
  (mirrored [c]
    "The card attributes it mirrors, e.g. `#{:card/title :card/lane}`.")
  (inbound [c event]
    "An external event, e.g. a webhook's body, as items: `[{:ref r
     :remote-at t :fields {card-attr v}}]`, `:fields` holding every
     mirrored attribute. Pure.")
  (outbound! [c ref fields cb]
    "Write `fields`, every mirrored attribute of a card, to external item
     `ref`. `cb` gets `{:result _}` or `{:error _}`.")
  (reconcile! [c since cb]
    "The external items changed since `since` (nil: all), as `inbound`
     gives them. `cb` gets `{:result {:items [...] :at t}}`, `:at` to pass
     as `since` next time, or `{:error _}`."))

;;=============================================================================
;; Fields: pure
;;=============================================================================

(defn normalize
  "`fields` as compared on both sides: every attribute of `attrs`, a
   missing flag false, missing tags empty."
  [attrs fields]
  (into {} (map (fn [k]
                  (let [v (get fields k)]
                    [k (case k
                         :card/archived? (boolean v)
                         :card/tags      (set v)
                         v)])))
        attrs))

(defn inbound-changes
  "What external `item` changes on `card`, given its `link`. Nil when the
   item is not newer than the last one seen. Else `:set`, the card
   attributes to change, and `:synced`, what the external item now has. A
   field equal to `:link/synced` did not change; one equal to
   `:link/pushing` is our own write coming back."
  [attrs link card {:keys [remote-at fields]}]
  (when-not (and remote-at (:link/remote-at link) (<= remote-at (:link/remote-at link)))
    (let [{:link/keys [synced pushing]} link
          ours?   (fn [[k v]] (or (= v (get synced k))
                                  (and (contains? pushing k) (= v (get pushing k)))))
          changed (into {} (remove ours?) (normalize attrs fields))
          current (normalize attrs card)]
      {:set    (into {} (remove (fn [[k v]] (= v (get current k)))) changed)
       :synced (merge synced changed)})))

(defn outbound-fields
  "The mirrored fields of `card` to write out, all of them, when they
   differ from what the external item has; else nil."
  [attrs link card]
  (let [fields (normalize attrs card)]
    (when (not= fields (normalize attrs (:link/synced link)))
      fields)))

^:rct/test
(comment
  (def attrs #{:card/title :card/lane :card/archived?})
  (normalize attrs {:card/title "T" :card/rank "a"}) ;=> {:card/title "T" :card/lane nil :card/archived? false}

  (def link {:link/synced {:card/title "T" :card/lane :todo :card/archived? false} :link/remote-at 10})
  (def card {:card/id "c" :card/title "T" :card/lane :todo})
  ;; an external rename
  (inbound-changes attrs link card {:remote-at 11 :fields {:card/title "U" :card/lane :todo}})
  ;=> {:set {:card/title "U"} :synced {:card/title "U" :card/lane :todo :card/archived? false}}
  ;; late or repeated: dropped
  (inbound-changes attrs link card {:remote-at 10 :fields {:card/title "U" :card/lane :todo}}) ;=> nil
  ;; unchanged outside, while the card moved in the app: the app's move stays
  (:set (inbound-changes attrs link (assoc card :card/lane :doing) {:remote-at 12 :fields {:card/title "T" :card/lane :todo}}))
  ;=> {}
  ;; our own write coming back
  (:set (inbound-changes attrs (assoc link :link/pushing {:card/title "T" :card/lane :doing :card/archived? false})
                         (assoc card :card/lane :done)
                         {:remote-at 12 :fields {:card/title "T" :card/lane :doing}}))
  ;=> {}
  ;; changed outside to what the card already has: nothing to set, synced follows
  (inbound-changes attrs link (assoc card :card/lane :doing) {:remote-at 12 :fields {:card/title "T" :card/lane :doing}})
  ;=> {:set {} :synced {:card/title "T" :card/lane :doing :card/archived? false}}

  (outbound-fields attrs link card) ;=> nil
  (outbound-fields attrs link (assoc card :card/lane :doing)) ;=> {:card/title "T" :card/lane :doing :card/archived? false}
  )

;;=============================================================================
;; A running connector
;;=============================================================================

(defn- on
  "Run `f` on connector `e`'s thread."
  [{:keys [^ScheduledExecutorService executor id]} f]
  (try
    (.execute executor (fn [] (try (f) (catch Throwable t (mu/log ::step-failed :connector id :error (ex-message t))))))
    (catch java.util.concurrent.RejectedExecutionException _ nil)))

(defn- board-data [{:keys [client]}] (conn/data client :board))

(defn- card-of [e card-id] (get (:cards (board-data e)) {:card/id card-id}))

(defn- busy? [{:keys [state]} card-id]
  (let [{:keys [in out]} @state]
    (or (contains? in card-id) (contains? out card-id))))

(declare push-card!)

(defn- push-link!
  "Write the card of `link` out when it differs from the external item."
  [{:keys [conn id attrs impl state] :as e} link]
  (let [card-id (:link/card link)
        card    (card-of e card-id)]
    (when (and card (not (busy? e card-id)))
      (when-let [fields (outbound-fields attrs link card)]
        (db/save-link! conn id (assoc link :link/pushing fields))
        (swap! state update :out conj card-id)
        (outbound! impl (:link/ref link) fields
                   (fn [{:keys [error]}]
                     (on e (fn []
                             (when-let [now (db/link @conn id (:link/ref link))]
                               (db/save-link! conn id (cond-> (assoc now :link/pushing nil)
                                                        (not error) (assoc :link/synced fields))))
                             (swap! state update :out disj card-id)
                             (if error
                               ;; the next reconcile tries again
                               (mu/log ::outbound-failed :connector id :ref (:link/ref link) :error error)
                               ;; edits made while it was writing
                               (push-card! e card-id))))))))))

(defn- push-card! [{:keys [conn id] :as e} card-id]
  (when-let [link (some #(when (= card-id (:link/card %)) %) (db/links @conn id))]
    (push-link! e link)))

(defn- push-all! [{:keys [conn id] :as e}]
  (run! #(push-link! e %) (db/links @conn id)))

(defn- changed!
  "Change card `card-id` on the replica with `f`. While the server has not
   answered, the card is not written out: its fields are on their way in.
   `on-error` runs when the server refuses it."
  [{:keys [client state id] :as e} card-id f on-error]
  (swap! state update :in conj card-id)
  (conn/change! client :board f
                (fn [{:keys [error]}]
                  (on e (fn []
                          (when error
                            (mu/log ::inbound-refused :connector id :card card-id :error error)
                            (on-error))
                          (swap! state update :in disj card-id)
                          (push-card! e card-id))))))

(defn- import-item!
  "A card and a link for an external item not seen before. A lane the
   project does not have is its first lane."
  [{:keys [conn id attrs project] :as e} {:keys [ref remote-at fields]}]
  (let [fields  (normalize attrs fields)
        p       (get (:projects (board-data e)) {:project/id project})
        lane-ids (set (map :lane/id (:project/lanes p)))
        lane    (or (lane-ids (:card/lane fields)) (:lane/id (first (:project/lanes p))))
        card-id (str (random-uuid))]
    (when p
      (db/save-link! conn id {:link/ref ref :link/card card-id :link/synced fields :link/remote-at remote-at})
      (changed! e card-id
                #(-> %
                     (board/add-card card-id project lane (or (not-empty (:card/title fields)) ref))
                     (board/edit-card card-id (dissoc fields :card/title :card/lane)))
                #(db/delete-link! conn id ref)))))

(defn- handle-item! [{:keys [conn id attrs] :as e} {:keys [ref remote-at] :as item}]
  (if-let [link (db/link @conn id ref)]
    (let [card-id (:link/card link)]
      (if-let [card (card-of e card-id)]
        (when-let [{to-set :set synced :synced} (inbound-changes attrs link card item)]
          (db/save-link! conn id (assoc link :link/synced synced
                                        :link/remote-at (or remote-at (:link/remote-at link))))
          (when (seq to-set)
            ;; refused: the link as it was, so the next reconcile tries again
            (changed! e card-id #(board/edit-card % card-id to-set) #(db/save-link! conn id link))))
        (mu/log ::card-gone :connector id :ref ref :card card-id)))
    (import-item! e item)))

(defn- reconcile-now! [{:keys [impl state id] :as e}]
  (reconcile! impl (:since @state)
              (fn [{:keys [result error]}]
                (on e (fn []
                        (if error
                          (mu/log ::reconcile-failed :connector id :error error)
                          (do (run! #(handle-item! e %) (:items result))
                              (swap! state assoc :since (:at result))))
                        (push-all! e))))))

(defn start
  "Run `connector` (as `db/connector` gives it) with `impl`, a `Connector`,
   as a sync client of `hub`. It reconciles once it has its project, then
   every `reconcile-ms`. Returns the running connector, for `receive!` and
   `stop!`."
  [{:keys [conn hub reconcile-ms] :or {reconcile-ms 300000}} {:connector/keys [id project]} impl]
  (let [attrs  (set (mirrored impl))
        writer (ksync/connector-writer id)
        state  (atom {:in #{} :out #{} :since nil :ready? false})
        client (remote-sync/connect
                (local/transport hub {::ksync/connector {:id id :project project :attrs attrs}})
                {:client-id writer
                 :replica   (lww/replica (assoc board/layout :actor writer))})
        e      {:id id :project project :attrs attrs :conn conn :impl impl :client client :state state
                :executor (Executors/newSingleThreadScheduledExecutor)}
        on-board (fn [{:keys [error]}]
                   (if error
                     (mu/log ::board-error :connector id :error error)
                     (on e (fn []
                             (if (:ready? @state)
                               (push-all! e)
                               (do (swap! state assoc :ready? true)
                                   (reconcile-now! e)))))))]
    (conn/subscribe! client :board '{:projects ?projects :cards ?cards}
                     {:mode :replica :scope [:connector]} on-board on-board)
    (.scheduleWithFixedDelay ^ScheduledExecutorService (:executor e)
                             #(when (:ready? @state) (reconcile-now! e))
                             reconcile-ms reconcile-ms TimeUnit/MILLISECONDS)
    (mu/log ::started :connector id :project project)
    e))

(defn receive!
  "An external event for running connector `e`, e.g. a webhook's body.
   Dropped before the connector has its project: the reconcile it then
   runs catches up."
  [{:keys [impl state] :as e} event]
  (on e #(when (:ready? @state)
           (run! (partial handle-item! e) (inbound impl event)))))

(defn reconcile-soon!
  "Reconcile running connector `e` now, rather than at its next turn."
  [e]
  (on e #(reconcile-now! e)))

(defn stop! [{:keys [client ^ScheduledExecutorService executor id]}]
  (remote-sync/close! client)
  (.shutdownNow executor)
  (mu/log ::stopped :connector id))

;;=============================================================================
;; Every connector
;;=============================================================================

(defn registry
  "The connectors of the server. `factories`: `{system (fn [connector]
   impl)}`, the kinds of connector it can run."
  [{:keys [conn hub factories] :as opts}]
  {:opts (assoc opts :factories (or factories {})) :running (atom {})})

(defn- run-connector! [{:keys [opts running]} connector]
  (if-let [make (get (:factories opts) (:connector/system connector))]
    (swap! running assoc (:connector/id connector) (start opts connector (make connector)))
    (mu/log ::no-factory :connector (:connector/id connector) :system (:connector/system connector))))

(defn start-all!
  "Run every connector in the database."
  [{:keys [opts] :as reg}]
  (doseq [c (db/connectors @(:conn opts))] (run-connector! reg c))
  reg)

(defn stop-all! [{:keys [running]}]
  (run! stop! (vals @running))
  (reset! running {}))

(defn add!
  "Add a connector of `system` to project `project` with `config`, and run
   it. Returns it."
  [{:keys [opts] :as reg} {:keys [project system config]}]
  (when-not (contains? (:factories opts) system)
    (throw (ex-info (str "No connector of kind " system) {:type :invalid :system system})))
  (let [c (db/create-connector! (:conn opts) {:connector/project project :connector/system system
                                              :connector/config config})]
    (run-connector! reg c)
    c))

(defn remove!
  "Stop connector `connector-id` and delete it with its links. Its cards
   stay."
  [{:keys [opts running]} connector-id]
  (some-> (get @running connector-id) stop!)
  (swap! running dissoc connector-id)
  (db/delete-connector! (:conn opts) connector-id))

(defn running
  "Running connector `connector-id`, or nil."
  [reg connector-id]
  (get @(:running reg) connector-id))
