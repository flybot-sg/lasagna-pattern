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
     changed on the card. An item older than the last one seen is
     dropped, as is one as old with the same fields (a copy fetched
     before our write landed), and a field equal to what the link says we
     wrote is our own write coming back.
   - Outbound: when a linked card's mirrored fields differ from what the
     external item has (`:link/synced`), they are written out with
     `outbound!`.
   - Reconcile: on start and every few minutes, the items changed since
     the last reconcile go through inbound, then every linked card through
     outbound. This catches missed webhooks, downtime and failed writes.

   Links are the connector's own bookkeeping, written to Datahike directly.
   Each connector's work runs on its own thread, one step at a time."
  (:require
   [clojure.string :as str]
   [com.brunobonacci.mulog :as mu]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.connector.local :as local]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww])
  (:import
   [java.util.concurrent Executors ExecutorService RejectedExecutionException ScheduledExecutorService
    ScheduledThreadPoolExecutor ThreadFactory TimeUnit]))

(defprotocol Connector
  (mirrored [c]
    "The card attributes it mirrors, e.g. `#{:card/title :card/lane}`.")
  (inbound [c event]
    "An external event, e.g. a webhook's body, as items: `[{:ref r
     :remote-at t :fields {card-attr v}}]`, `:fields` holding every
     mirrored attribute, `:remote-at` when the item last changed outside,
     in epoch milliseconds. `:import? false` marks an item that becomes a
     card only if it is linked already, e.g. one without the import label.
     `:listed`, when an event says more than the item's state does (e.g.
     GitHub's reopen), the fields as `reconcile!` would give them: they
     are what a copy of the same moment is compared with.
     A `:card/lane` the project does not have, or none, is its first lane.
     `:no-lane? true` marks an item that names no lane, e.g. an issue
     without a lane label: it is imported into the first lane, taken as
     the item's own so that nothing is written back, and a linked card
     keeps its lane, wherever the first lane is now.
     Pure.")
  (outbound! [c ref fields cb]
    "Write `fields`, every mirrored attribute of a card, to external item
     `ref`. `cb` gets `{:result _}` or `{:error _}`.")
  (reconcile! [c since cb]
    "The external items changed at or after `since`, epoch milliseconds
     (nil: all), as `inbound` gives them. `cb` gets `{:result {:items [...]
     :at t}}`, `:at` the time to pass as `since` next time, or `{:error _}`.
     `since` may go back: an item that could not be taken in is asked for
     again."))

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

(defn seen-fields
  "What the link keeps of external `item` (`:link/seen`): its fields as a
   reconcile lists them."
  [attrs {:keys [fields listed]}]
  (normalize attrs (or listed fields)))

(defn inbound-changes
  "What external `item` changes on `card`, given its `link`. Nil when the
   item is older than the last one seen, or as old with the fields then
   seen (`:link/seen`). Else `:set`, the card attributes to change,
   `:synced`, what the external item now has, and `:seen`. A field equal
   to `:link/synced` did not change; one equal to `:link/pushing` is our
   own write coming back. A blank title is not taken in: a card's title
   cannot be blank. An item with `:no-lane?` leaves the lane as synced."
  [attrs link card {:keys [remote-at fields no-lane?] :as item}]
  ;; an item as old as the last one seen is compared with it, not dropped:
  ;; a tracker's clock may count whole seconds (GitHub's does), so a second
  ;; edit within the second has the same time, as does an item whose
  ;; labels were renamed. The same fields at the same time are a repeated
  ;; delivery, or a copy fetched before our write landed: comparing those
  ;; with `:link/synced`, which our write has moved on, would undo it.
  (when-not (and remote-at (:link/remote-at link)
                 (or (< remote-at (:link/remote-at link))
                     (and (= remote-at (:link/remote-at link))
                          (= (seen-fields attrs item) (:link/seen link)))))
    (let [{:link/keys [synced pushing]} link
          ours?   (fn [[k v]] (or (= v (get synced k))
                                  (and (contains? pushing k) (= v (get pushing k)))
                                  ;; a card always has a title (see `import-item!`)
                                  (and (= :card/title k) (str/blank? v))))
          changed (into {} (remove ours?) (cond-> (normalize attrs fields)
                                            no-lane? (assoc :card/lane (:card/lane synced))))
          current (normalize attrs card)]
      {:set    (into {} (remove (fn [[k v]] (= v (get current k)))) changed)
       :synced (merge synced changed)
       :seen   (seen-fields attrs item)})))

(defn outbound-fields
  "The mirrored fields of `card` to write out, all of them, when they
   differ from what the external item has; else nil. A card titled with
   its ref stands for an item with a blank title (see `import-item!`): the
   blank title is what goes out."
  [attrs link card]
  (let [synced (normalize attrs (:link/synced link))
        fields (cond-> (normalize attrs card)
                 (and (contains? attrs :card/title)
                      (str/blank? (:card/title synced))
                      (= (:link/ref link) (:card/title card)))
                 (assoc :card/title (:card/title synced)))]
    (when (not= fields synced)
      fields)))

^:rct/test
(comment
  (def attrs #{:card/title :card/lane :card/archived?})
  (normalize attrs {:card/title "T" :card/rank "a"}) ;=> {:card/title "T" :card/lane nil :card/archived? false}

  (def link {:link/synced {:card/title "T" :card/lane :todo :card/archived? false}
             :link/seen   {:card/title "T" :card/lane :todo :card/archived? false}
             :link/remote-at 10})
  (def card {:card/id "c" :card/title "T" :card/lane :todo})
  ;; an external rename
  (inbound-changes attrs link card {:remote-at 11 :fields {:card/title "U" :card/lane :todo}})
  ;=> {:set {:card/title "U"} :synced {:card/title "U" :card/lane :todo :card/archived? false}
  ;    :seen {:card/title "U" :card/lane :todo :card/archived? false}}
  ;; late: dropped
  (inbound-changes attrs link card {:remote-at 9 :fields {:card/title "U" :card/lane :todo}}) ;=> nil
  ;; as old as the last one seen, other fields: an edit within the same second, taken
  (:set (inbound-changes attrs link card {:remote-at 10 :fields {:card/title "U" :card/lane :todo}})) ;=> {:card/title "U"}
  ;; as old, the same fields: a repeated delivery, dropped
  (inbound-changes attrs link card {:remote-at 10 :fields {:card/title "T" :card/lane :todo}}) ;=> nil
  ;; ... even once our rename has been written out: the copy predates it
  (inbound-changes attrs (assoc-in link [:link/synced :card/title] "V") (assoc card :card/title "V")
                   {:remote-at 10 :fields {:card/title "T" :card/lane :todo}})
  ;=> nil
  ;; an event saying more than the state: kept as listed, so a listed copy is the same
  (:seen (inbound-changes attrs link card {:remote-at 11 :fields {:card/title "T" :card/lane nil}
                                           :listed {:card/title "T" :card/lane :done}}))
  ;=> {:card/title "T" :card/lane :done :card/archived? false}
  ;; unchanged outside, while the card moved in the app: the app's move stays
  (:set (inbound-changes attrs link (assoc card :card/lane :doing) {:remote-at 12 :fields {:card/title "T" :card/lane :todo}}))
  ;=> {}
  ;; our own write coming back
  (:set (inbound-changes attrs (assoc link :link/pushing {:card/title "T" :card/lane :doing :card/archived? false})
                         (assoc card :card/lane :done)
                         {:remote-at 12 :fields {:card/title "T" :card/lane :doing}}))
  ;=> {}
  ;; changed outside to what the card already has: nothing to set, synced follows
  (dissoc (inbound-changes attrs link (assoc card :card/lane :doing) {:remote-at 12 :fields {:card/title "T" :card/lane :doing}}) :seen)
  ;=> {:set {} :synced {:card/title "T" :card/lane :doing :card/archived? false}}

  ;; a blank title outside leaves the card's
  (:set (inbound-changes attrs link card {:remote-at 12 :fields {:card/title " " :card/lane :todo}})) ;=> {}
  ;; naming no lane leaves the card's, and the one synced
  (dissoc (inbound-changes attrs link (assoc card :card/lane :doing)
                           {:remote-at 12 :fields {:card/title "U" :card/lane nil} :no-lane? true}) :seen)
  ;=> {:set {:card/title "U"} :synced {:card/title "U" :card/lane :todo :card/archived? false}}

  (outbound-fields attrs link card) ;=> nil
  (outbound-fields attrs link (assoc card :card/lane :doing)) ;=> {:card/title "T" :card/lane :doing :card/archived? false}
  ;; blank outside, the ref on the card: the blank title goes out, until renamed in the app
  (def blank (-> link (assoc :link/ref "o/r#3") (assoc-in [:link/synced :card/title] "")))
  (outbound-fields attrs blank (assoc card :card/title "o/r#3")) ;=> nil
  (:card/title (outbound-fields attrs blank (assoc card :card/title "o/r#3" :card/lane :doing))) ;=> ""
  (:card/title (outbound-fields attrs blank (assoc card :card/title "Named"))) ;=> "Named"
  )

(defn undo
  "Link `now` without what one step wrote, `before` → `after`, where it
   still holds what the step wrote: a later write stays."
  [before after now]
  (cond-> (assoc now :link/synced
                 (reduce-kv (fn [s k v]
                              (if (= v (get s k)) (assoc s k (get (:link/synced before) k)) s))
                            (:link/synced now) (:link/synced after)))
    (and (= (:link/remote-at now) (:link/remote-at after))
         (= (:link/seen now) (:link/seen after)))
    (-> (dissoc :link/remote-at :link/seen)
        (merge (select-keys before [:link/remote-at :link/seen])))))

^:rct/test
(comment
  (def before {:link/synced {:card/title "T" :card/lane :todo} :link/remote-at 10})
  (def after  {:link/synced {:card/title "U" :card/lane :todo} :link/remote-at 11})
  (undo before after after) ;=> before
  ;; a push that finished meanwhile synced the lane: it stays
  (undo before after {:link/synced {:card/title "U" :card/lane :doing} :link/remote-at 11 :link/pushing nil})
  ;=> {:link/synced {:card/title "T" :card/lane :doing} :link/remote-at 10 :link/pushing nil}
  ;; a newer item was seen meanwhile: its time stays
  (:link/remote-at (undo before after (assoc after :link/remote-at 12))) ;=> 12
  ;; the item last seen goes back with its time
  (def seen-before (assoc before :link/seen {:card/title "T"}))
  (def seen-after  (assoc after :link/seen {:card/title "U"}))
  ((juxt :link/remote-at :link/seen) (undo seen-before seen-after seen-after)) ;=> [10 {:card/title "T"}]
  )

;;=============================================================================
;; A running connector
;;=============================================================================

(defn- on
  "Run `f` on connector `e`'s thread, unless it has stopped by then."
  [{:keys [^ScheduledExecutorService executor id state]} f]
  (try
    (.execute executor (fn []
                         (when-not (:stopped? @state)
                           (try (f) (catch Throwable t (mu/log ::step-failed :connector id :error (ex-message t)))))))
    (catch RejectedExecutionException _ nil)))

(defn- once
  "`f` as a callback called once: later calls do nothing, and it is called
   with `timeout-value` when nothing called it within `:callback-ms`."
  [{:keys [^ScheduledExecutorService executor callback-ms]} timeout-value f]
  (let [done (atom false)
        g    (fn [r] (when (compare-and-set! done false true) (f r)))]
    (try (.schedule executor ^Runnable (fn [] (g timeout-value)) (long callback-ms) TimeUnit/MILLISECONDS)
         (catch RejectedExecutionException _ nil))
    g))

(defn- board-data [{:keys [client]}] (conn/data client :board))

(defn- card-of [e card-id] (get (:cards (board-data e)) {:card/id card-id}))

(defn- busy? [{:keys [state]} card-id]
  (let [{:keys [in out]} @state]
    (or (contains? in card-id) (contains? out card-id))))

(defn- ask-again!
  "An item changed at `remote-at` could not be taken in: the next
   reconcile asks for it again."
  [{:keys [state]} remote-at]
  (swap! state update :since #(when (and % (int? remote-at)) (min % (dec remote-at)))))

(defn- failed!
  "Keep `error` of `step` as the connector's last error, for its status."
  [{:keys [state]} step error]
  (swap! state assoc :error {:at      (System/currentTimeMillis)
                             :step    step
                             :message (if (map? error)
                                        (or (:message error) (some-> (:type error) name) (pr-str error))
                                        (str error))}))

(declare push-card!)

(defn- push-link!
  "Write the card of `link` out when it differs from the external item.
   However `outbound!` ends, by its callback, by throwing, or by never
   answering, the card is freed and `:link/pushing` cleared."
  [{:keys [conn id attrs impl state] :as e} link]
  (let [card-id (:link/card link)
        card    (card-of e card-id)]
    (when (and card (not (busy? e card-id)))
      (when-let [fields (outbound-fields attrs link card)]
        (db/save-link! conn id (assoc link :link/pushing fields))
        (swap! state update :out conj card-id)
        (let [done (once e {:error {:type :timeout}}
                         (fn [{:keys [error]}]
                           (on e (fn []
                                   (when-let [now (db/link @conn id (:link/ref link))]
                                     (db/save-link! conn id (cond-> (assoc now :link/pushing nil)
                                                              (not error) (assoc :link/synced fields))))
                                   (swap! state update :out disj card-id)
                                   (if error
                                     ;; the next reconcile tries again
                                     (do (mu/log ::outbound-failed :connector id :ref (:link/ref link) :error error)
                                         (failed! e :outbound error))
                                     ;; edits made while it was writing
                                     (push-card! e card-id))))))]
          (try (outbound! impl (:link/ref link) fields done)
               (catch Throwable t (done {:error {:type :exception :message (ex-message t)}}))))))))

(defn- push-card! [{:keys [conn id] :as e} card-id]
  (when-let [link (some #(when (= card-id (:link/card %)) %) (db/links @conn id))]
    (push-link! e link)))

(defn- push-all! [{:keys [conn id] :as e}]
  (run! #(push-link! e %) (db/links @conn id)))

(defn- changed!
  "Change card `card-id` on the replica with `f`. Until the server answers,
   or `:callback-ms` passes, the card is not written out: its fields are
   on their way in. `on-error` runs when the server refuses it, or it
   throws."
  [{:keys [client state id] :as e} card-id f on-error]
  (swap! state update :in conj card-id)
  (let [release (once e nil (fn [_] (on e (fn []
                                            (swap! state update :in disj card-id)
                                            (push-card! e card-id)))))
        answer  (fn [{:keys [error]}]
                  (when error
                    (on e (fn []
                            (mu/log ::inbound-refused :connector id :card card-id :error error)
                            (failed! e :inbound error)
                            (on-error))))
                  (release nil))]
    (try (conn/change! client :board f answer)
         (catch Throwable t (answer {:error {:type :exception :message (ex-message t)}})))))

(defn- import-item!
  "A card and a link for an external item not seen before. A lane the
   project does not have is its first lane, and a blank title is the
   item's ref; the link keeps the item's own, so that the ref is not
   written back as its title (see `outbound-fields`), but for an item
   naming no lane, whose lane is the one it was given."
  [{:keys [conn id attrs project] :as e} {:keys [ref remote-at fields no-lane?] :as item}]
  (let [p        (get (:projects (board-data e)) {:project/id project})
        lane-ids (set (map :lane/id (:project/lanes p)))
        fields   (normalize attrs fields)
        lane     (or (lane-ids (:card/lane fields)) (:lane/id (first (:project/lanes p))))
        card-id  (str (random-uuid))]
    (if-not (and p lane)
      (do (mu/log ::import-skipped :connector id :ref ref :reason "the project is not loaded or has no lanes")
          (ask-again! e remote-at))
      (do (db/save-link! conn id {:link/ref ref :link/card card-id
                                  :link/synced (cond-> fields no-lane? (assoc :card/lane lane))
                                  :link/seen (seen-fields attrs item) :link/remote-at remote-at})
          (changed! e card-id
                    #(-> %
                         (board/add-card card-id project lane
                                         (if (str/blank? (:card/title fields)) ref (:card/title fields)))
                         (board/edit-card card-id (dissoc fields :card/title :card/lane)))
                    #(do (db/delete-link! conn id ref)
                         (ask-again! e remote-at)))))))

(defn- known-lane
  "What linked `item` changes on `card` (see `inbound-changes`), with a
   lane the project has: a lane to set that it does not have, or none, is
   the first lane, as for a card whose lane was removed
   (`board/card-lane`). What changed is decided on the item's own values,
   and `:synced` keeps them, so that the card's lane goes out to it."
  [{:keys [attrs project] :as e} link card item]
  (let [p  (get (:projects (board-data e)) {:project/id project})
        ch (inbound-changes attrs link card item)]
    (if (and ch p (contains? (:set ch) :card/lane))
      (let [lane (board/card-lane p {:card/lane (get-in ch [:set :card/lane])})]
        (if (= lane (:card/lane card))
          (update ch :set dissoc :card/lane)
          (assoc-in ch [:set :card/lane] lane)))
      ch)))

(defn- handle-item! [{:keys [conn id attrs] :as e} {:keys [ref remote-at] :as item}]
  (cond
    (and (some? remote-at) (not (int? remote-at)))
    (mu/log ::bad-item :connector id :ref ref :reason ":remote-at is not epoch milliseconds")

    :else
    (if-let [link (db/link @conn id ref)]
      (let [card-id (:link/card link)]
        (if-let [card (card-of e card-id)]
          (when-let [{to-set :set synced :synced seen :seen} (known-lane e link card item)]
            (let [after (assoc link :link/synced synced :link/seen seen
                               :link/remote-at (or remote-at (:link/remote-at link)))]
              (db/save-link! conn id after)
              (when (seq to-set)
                (changed! e card-id #(board/edit-card % card-id to-set)
                          ;; refused: undo what this step wrote, and ask again
                          #(do (when-let [now (db/link @conn id ref)]
                                 (db/save-link! conn id (undo link after now)))
                               (ask-again! e remote-at))))))
          ;; not in its replica: moved to another project, for good; or
          ;; not shown for now, so asked for again by the next reconcile
          (let [moved? (not= (:project e) (:card/project (db/card @conn card-id)))]
            (mu/log ::card-not-shown :connector id :ref ref :card card-id :moved? moved?)
            (when-not moved? (ask-again! e remote-at)))))
      (when-not (false? (:import? item))
        (import-item! e item)))))

(defn- reconcile-now! [{:keys [impl state id] :as e} & [{:keys [all?]}]]
  (let [done (once e {:error {:type :timeout}}
                   (fn [{:keys [result error]}]
                     (on e (fn []
                             (if error
                               (do (mu/log ::reconcile-failed :connector id :error error)
                                   (failed! e :reconcile error))
                               ;; first, so that an item not taken in can move it back
                               (do (swap! state assoc :since (:at result) :reconciled-at (System/currentTimeMillis))
                                   (doseq [item (:items result) :while (not (:stopped? @state))]
                                     (handle-item! e item))))
                             (push-all! e)))))]
    (try (reconcile! impl (when-not all? (:since @state)) done)
         (catch Throwable t (done {:error {:type :exception :message (ex-message t)}})))))

(defn- subscribe!
  "Subscribe to the connector's project. Once it has it, it reconciles; a
   subscription that fails is tried again after `:retry-ms`."
  [{:keys [client state id retry-ms ^ScheduledExecutorService executor] :as e}]
  (let [on-board (fn [{:keys [error]}]
                   (cond
                     (and error (:ready? @state))
                     (mu/log ::board-error :connector id :error error)

                     error
                     (do (mu/log ::subscribe-failed :connector id :error error)
                         (failed! e :subscribe error)
                         (try (.schedule executor ^Runnable
                                         (fn [] (conn/unsubscribe! client :board (fn [_] (subscribe! e))))
                                         (long retry-ms) TimeUnit/MILLISECONDS)
                              (catch RejectedExecutionException _ nil)))

                     :else
                     (on e (fn []
                             (if (:ready? @state)
                               (push-all! e)
                               (do (swap! state assoc :ready? true)
                                   (reconcile-now! e)))))))]
    (conn/subscribe! client :board '{:projects ?projects :cards ?cards}
                     {:mode :replica :scope [:connector]} on-board on-board)))

(defn start
  "Run `connector` (as `db/connector` gives it) with `impl`, a `Connector`,
   as a sync client of `hub`. It reconciles once it has its project, then
   every `reconcile-ms`. Options, in milliseconds: `:reconcile-ms` (5
   minutes), `:callback-ms`, how long to wait for a callback (1 minute),
   `:retry-ms`, before subscribing again after a failure (30 seconds).
   Returns the running connector, for `receive!` and `stop!`."
  [{:keys [conn hub reconcile-ms callback-ms retry-ms]
    :or   {reconcile-ms 300000 callback-ms 60000 retry-ms 30000}}
   {:connector/keys [id project system config]} impl]
  (let [attrs  (set (mirrored impl))
        writer (ksync/connector-writer id)
        ;; `:reconciled-at` and `:error`, the last one, are its status
        state  (atom {:in #{} :out #{} :since nil :ready? false :reconciled-at nil :error nil})
        client (remote-sync/connect
                (local/transport hub {::ksync/connector {:id id :project project :attrs attrs}})
                {:client-id writer
                 :replica   (lww/replica (assoc board/layout :actor writer))})
        e      {:id id :project project :system system :config config
                :attrs attrs :conn conn :impl impl :client client :state state
                :callback-ms callback-ms :retry-ms retry-ms
                :executor (doto (ScheduledThreadPoolExecutor. 1)
                            ;; on shutdown, timers and the periodic reconcile are dropped
                            (.setExecuteExistingDelayedTasksAfterShutdownPolicy false)
                            (.setContinueExistingPeriodicTasksAfterShutdownPolicy false))}]
    ;; a write a stopped run left unanswered is not on its way: its value
    ;; coming back must not be taken for our own (see `inbound-changes`)
    (doseq [l (db/links @conn id) :when (:link/pushing l)]
      (db/save-link! conn id (assoc l :link/pushing nil)))
    (subscribe! e)
    ;; through `on`: a reconcile that throws is logged, and the next one runs
    (.scheduleWithFixedDelay ^ScheduledExecutorService (:executor e)
                             #(on e (fn [] (when (:ready? @state) (reconcile-now! e))))
                             reconcile-ms reconcile-ms TimeUnit/MILLISECONDS)
    (mu/log ::started :connector id :project project)
    e))

(defn receive!
  "An external event for running connector `e`, e.g. a webhook's body.
   Dropped before the connector has its project: the reconcile it then
   runs catches up."
  [{:keys [impl state] :as e} event]
  (on e #(when (:ready? @state)
           (doseq [item (inbound impl event) :while (not (:stopped? @state))]
             (handle-item! e item)))))

(defn reconcile-soon!
  "Reconcile running connector `e` now, rather than at its next turn. With
   `{:all? true}`, every external item, not only those changed since the
   last reconcile: for a change the tracker does not date, e.g. GitHub's
   label renames."
  ([e] (reconcile-soon! e {}))
  ([e opts] (on e #(reconcile-now! e opts))))

(defn stop!
  "Stop running connector `e`: steps not begun are dropped, and the one it
   is in ends, not interrupted (an interrupted transaction may still land
   later), before this returns."
  [{:keys [client ^ScheduledThreadPoolExecutor executor id state]}]
  (swap! state assoc :stopped? true)
  (remote-sync/close! client)
  (.shutdown executor)
  (when-not (.awaitTermination executor 10 TimeUnit/SECONDS)
    (mu/log ::stop-timed-out :connector id))
  (mu/log ::stopped :connector id))

;;=============================================================================
;; Every connector
;;=============================================================================

(defn registry
  "The connectors of the server. `factories`: `{system (fn [connector]
   impl)}`, the kinds of connector it can run. A factory throws, with
   `{:type :invalid}` in its data, for a config it cannot run."
  [{:keys [conn hub factories] :as opts}]
  {:opts    (assoc opts :factories (or factories {}))
   :running (atom {})   ; id -> running connector
   :failed  (atom {})   ; id -> why it could not start, as a status's `:error`
   ;; adding, changing and removing, one at a time
   :lock    (Object.)
   ;; restarts, off the thread that asked: stopping waits on each connector
   :worker  (Executors/newSingleThreadExecutor
             (reify ThreadFactory
               (newThread [_ r] (doto (Thread. ^Runnable r "connector-restarts") (.setDaemon true)))))})

(defn systems
  "The kinds of connector `reg` can run."
  [reg]
  (vec (sort (keys (:factories (:opts reg))))))

(defn- impl-of
  "The `Connector` for `connector`, made by its system's factory. Throws
   when there is no such factory, or the config is invalid."
  [{:keys [opts]} {:connector/keys [system] :as connector}]
  (let [make (or (get (:factories opts) system)
                 (throw (ex-info (str "This server cannot run " (some-> system name) " connectors")
                                 {:type :invalid :system system})))]
    (make connector)))

(defn- start-one!
  "Start `connector`, with `impl` or its factory's, or keep why it cannot
   start for its status."
  ([reg connector] (start-one! reg connector nil))
  ([{:keys [opts running failed] :as reg} {:connector/keys [id system] :as connector} impl]
   (try
     (swap! running assoc id (start opts connector (or impl (impl-of reg connector))))
     (swap! failed dissoc id)
     (catch Exception e
       (swap! failed assoc id {:at (System/currentTimeMillis) :step :start :message (ex-message e)})
       (mu/log ::start-failed :connector id :system system :error (ex-message e))))))

(defn- stop-one! [{:keys [running failed]} connector-id]
  (some-> (get @running connector-id) stop!)
  (swap! running dissoc connector-id)
  (swap! failed dissoc connector-id))

(defn- target
  "What a connector mirrors to: its system and repo (or whole config)."
  [{:connector/keys [system config]}]
  [system (if-let [repo (:repo config)] (str/lower-case repo) config)])

(defn- refuse-twin!
  "Throw when another connector of `c`'s project mirrors to the same
   target: each would import every item, as a card of its own."
  [{:keys [opts]} c]
  (when (some #(and (not= (:connector/id c) (:connector/id %)) (= (target c) (target %)))
              (db/connectors @(:conn opts) (:connector/project c)))
    (throw (ex-info (str "This project has a connector to " (or (:repo (:connector/config c)) "that") " already")
                    {:type :invalid}))))

(defn start-all!
  "Run every connector in the database. One that fails to start, e.g. for
   missing credentials, is logged, and its status says why: the others,
   and the server, still start."
  [{:keys [opts lock] :as reg}]
  (locking lock
    (run! #(start-one! reg %) (db/connectors @(:conn opts))))
  reg)

(defn stop-all! [{:keys [running failed lock ^ExecutorService worker]}]
  ;; restarts not begun are dropped; one under way ends first
  (.shutdownNow worker)
  (locking lock
    (run! stop! (vals @running))
    (reset! running {})
    (reset! failed {})))

(defn add!
  "Add a connector of `system` to project `project` with `config`, and run
   it. Returns it. Throws, adding nothing, when `reg` cannot run it (no
   such system, or an invalid config) or the project has a connector to
   the same repo, with `{:type :invalid}`. One that fails to start is
   kept, and its status says why."
  [{:keys [opts lock] :as reg} {:keys [project system config]}]
  (locking lock
    (let [c    {:connector/id (str (random-uuid)) :connector/project project
                :connector/system system :connector/config (or config {})}
          impl (impl-of reg c)
          _    (refuse-twin! reg c)
          c    (db/create-connector! (:conn opts) c)]
      (start-one! reg c impl)
      c)))

(defn update!
  "Replace the config of connector `connector-id` with `config`, and run it
   again with it. Returns it, or nil when there is no such connector.
   Throws, changing nothing, as `add!` does."
  [{:keys [opts lock] :as reg} connector-id config]
  (locking lock
    (when-let [c (db/connector @(:conn opts) connector-id)]
      (let [c    (assoc c :connector/config (or config {}))
            impl (impl-of reg c)]
        (refuse-twin! reg c)
        (stop-one! reg connector-id)
        (let [c (db/set-connector-config! (:conn opts) connector-id (:connector/config c))]
          (start-one! reg c impl)
          c)))))

(defn restart!
  "Run the connectors of project `project-id` again, e.g. when its lanes
   changed: a connector reads them as it starts. One that could not start
   is tried again. In the background: returns at once."
  [{:keys [opts lock ^ExecutorService worker] :as reg} project-id]
  (try
    (.execute worker
              #(try
                 (locking lock
                   (doseq [c (db/connectors @(:conn opts) project-id)]
                     (stop-one! reg (:connector/id c))
                     (start-one! reg c)))
                 (catch Throwable t (mu/log ::restart-failed :project project-id :error (ex-message t)))))
    (catch RejectedExecutionException _ nil)))

(defn remove!
  "Stop connector `connector-id` and delete it with its links. Its cards
   stay."
  [{:keys [opts lock] :as reg} connector-id]
  (locking lock
    (stop-one! reg connector-id)
    (db/delete-connector! (:conn opts) connector-id)))

(defn status
  "How connector `connector-id` is doing: `{:running? :ready? :reconciled-at
   :error}`, `:ready?` once it has its project, `:reconciled-at` the end of
   its last reconcile, `:error` the last thing that failed, `{:at :step
   :message}`, `:step` one of `:start`, `:subscribe`, `:reconcile`,
   `:inbound` or `:outbound`. Times are epoch milliseconds."
  [{:keys [running failed]} connector-id]
  (if-let [{:keys [state]} (get @running connector-id)]
    (let [{:keys [ready? reconciled-at error]} @state]
      (cond-> {:running? true :ready? ready?}
        reconciled-at (assoc :reconciled-at reconciled-at)
        error         (assoc :error error)))
    (cond-> {:running? false :ready? false}
      (get @failed connector-id) (assoc :error (get @failed connector-id)))))

(defn running
  "Running connector `connector-id`, or nil. Without an id, every running
   connector: each has its `:id`, `:project`, `:system` and `:config`."
  ([reg]
   (vals @(:running reg)))
  ([reg connector-id]
   (get @(:running reg) connector-id)))
