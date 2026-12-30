(ns sg.flybot.kanban.server.system.sync
  "The board over `sync`: every client holds a replica of the projects and
   cards it may see, edits it, and the accept function here writes the
   edits to Datahike.

   - `source`: the canonical tree, every project and card.
   - `member-tree`: a user's tree, the projects they are a member of and
     their cards. Its `:cards` also decides what the user may write
     (`tx-for`), so the accept function needs no permission code of its
     own: it writes through the tree, as a pull mutation does.
   - `accept`: one Datahike transaction per proposal, of the changed
     attributes only."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [flybot.oie.core :as oie]
            [sg.flybot.kanban.board :as board]
            [sg.flybot.kanban.server.system.db :as db]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.server :as server]
            [com.brunobonacci.mulog :as mu]
            [sg.flybot.lasagna.sync.path :as path]))

;;=============================================================================
;; Trees
;;=============================================================================

(defn- entities
  "A read-only collection of entities keyed by `id-key`: `(get c {id-key
   v})` with `fetch`, `(seq c)` with `list-all`."
  [id-key fetch list-all]
  (let [all (delay (list-all))]
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf]
        (if-some [id (and (map? q) (= 1 (count q)) (get q id-key))]
          (if-some [e (fetch id)] e nf)
          ;; any other query: the first match
          (or (some #(when (= q (select-keys % (keys q))) %) @all) nf)))
      clojure.lang.Seqable
      (seq [_] (seq @all)))))

(defn source
  "The canonical tree: every project and card, as of now."
  [conn]
  (let [db @conn]
    {:projects (entities :project/id #(db/project db %) #(db/projects db))
     :cards    (entities :card/id #(db/card db %) #(db/cards db))}))

(defprotocol CardWrites
  (tx-for [cards proposal]
    "Transaction data for the card changes of `proposal`, as this tree's
     user may make them. Throws `{:type :forbidden}` or `{:type :invalid}`."))

(defn- refuse [type message data]
  (throw (ex-info message (assoc data :type type))))

(def ^:private writers #{:editor :admin})

(defn- card-changes
  "`{card-id attrs}` of what `proposal` changes. Only card attributes."
  [{:keys [paths removed]}]
  (doseq [path removed :when (= 2 (count path))]
    (refuse :forbidden "Cards are archived, not deleted" {:path path}))
  (reduce (fn [acc path]
            (let [[coll q attr] path]
              (if (and (= :cards coll) (= 3 (count path)) (string? (:card/id q))
                       (= 1 (count q)) (contains? board/writable-keys attr))
                (update acc (:card/id q) (fnil conj #{}) attr)
                (refuse :forbidden "Only card attributes can be changed here" {:path path}))))
          {} paths))

(defn- card-tx-for
  [db user-id roles {:keys [before after] :as proposal}]
  (let [can-write? #(contains? writers (get roles %))]
    (vec
      (mapcat
        (fn [[id attrs]]
          (let [q {:card/id id}
                existing (db/card db id)
                before-c (path/get-path before [:cards q] nil)
                after-c (path/get-path after [:cards q] nil)
                card (if existing
                       (reduce (fn [c k]
                                 (if-some [v (get after-c k)]
                                   (assoc c k v)
                                   (dissoc c k)))
                         existing
                         attrs)
                       (select-keys after-c board/card-keys))
                project (db/project db (:card/project card))]
            (cond (and existing (not (can-write? (:card/project existing))))
                    (refuse :forbidden
                            "You cannot edit this project's cards"
                            {:card id})
                  (not (can-write? (:card/project card)))
                    (refuse :forbidden
                            "You cannot add cards to this project"
                            {:card id})
                  (and existing (contains? attrs :card/id))
                    (refuse :forbidden "A card's id cannot change" {:card id}))
            (when-let [problem (board/card-problem project
                                                   card
                                                   (or (nil? existing)
                                                       (contains? attrs
                                                                  :card/lane)))]
              (refuse :invalid problem {:card id}))
            (db/card-tx user-id
                        (when existing
                          (assoc existing :card/tags (:card/tags before-c)))
                        card
                        attrs)))
        (card-changes proposal)))))

(defn- tree
  "A tree of the projects in `roles` (`{project-id role}`) and their cards,
   whose `:cards` writes with `tx-for-fn`."
  [db roles tx-for-fn]
  (let [mine? #(contains? roles %)]
    {:projects (entities :project/id
                         #(when (mine? %) (db/project db %))
                         #(filterv (comp mine? :project/id) (db/projects db)))
     :cards    (let [cards (entities :card/id
                                     #(let [c (db/card db %)] (when (mine? (:card/project c)) c))
                                     #(db/cards db (set (keys roles))))]
                 (reify
                   clojure.lang.ILookup
                   (valAt [_ q] (get cards q))
                   (valAt [_ q nf] (get cards q nf))
                   clojure.lang.Seqable
                   (seq [_] (seq cards))
                   CardWrites
                   (tx-for [_ proposal] (tx-for-fn proposal))))}))

(defn member-tree
  "The tree of `user-id`: the projects they are a member of, and their
   cards. Viewers read; editors and admins also write cards."
  [conn user-id]
  (let [db    @conn
        roles (db/memberships db user-id)]
    (tree db roles #(card-tx-for db user-id roles %))))

(defn connector-writer
  "Who a connector's writes are by, as `:card/updated-by` and `:tx/by`."
  [connector-id]
  (str "connector:" connector-id))

(defn connector-tree
  "The tree of connector `id`: its project and the project's cards. It
   creates cards there, and changes only the attributes it mirrors,
   `attrs`, as `connector:<id>`."
  [conn {:keys [id project attrs]}]
  (let [db    @conn
        roles {project :editor}]
    (tree db roles
          (fn [proposal]
            (doseq [[card-id changed] (card-changes proposal)
                    :when (db/card db card-id)
                    :let  [others (remove (set attrs) changed)]
                    :when (seq others)]
              (refuse :forbidden "A connector changes only the attributes it mirrors"
                      {:card card-id :attrs (vec others)}))
            (card-tx-for db (connector-writer id) roles proposal)))))

;;=============================================================================
;; Server
;;=============================================================================

(defn request-user
  "The logged-in user id of a Ring request, or nil."
  [request]
  (:user-id (oie/get-identity request)))

(defn role-tree
  "The `:data` of the sync server: a logged-in user's tree, a connector's
   (`::connector` is set only by connectors, in process; see
   `server.connector.local`), else nothing."
  [conn request]
  (if-let [c (::connector request)]
    {:connector (connector-tree conn c)}
    (when-let [uid (request-user request)]
      {:member (member-tree conn uid)})))

(defn client-id
  "A connection's client id: its user's, so no one else can take it over,
   then the client's own."
  [request]
  (when-let [uid (request-user request)]
    (when-let [client (remote-sync/default-client-id (dissoc request :session/key))]
      (str "user:" uid "/" client))))

(defn user-clients?
  "A `resync!` predicate: the clients of `user-id`."
  [user-id]
  (let [prefix (str "user:" user-id "/")]
    (fn [cid _] (str/starts-with? cid prefix))))

(defn- transient?
  "Whether `e` is a failure to reach the database, which may pass, rather
   than one the change itself causes, e.g. a value the schema refuses.
   Covers the `:mem` and `:file` stores kanban allows; a JDBC backend
   would need its own, e.g. `java.sql.SQLTransientException`."
  [e]
  (some #(or (instance? java.io.IOException %)
             (instance? java.util.concurrent.TimeoutException %))
        (take-while some? (iterate ex-cause e))))

(defn make-accept
  "The accept function: writes a proposal through the proposer's tree."
  [conn]
  (fn [{:keys [tree] :as proposal} cb]
    (let [result (try
                   (let [tx (tx-for (:cards tree) proposal)]
                     (when (seq tx) (d/transact conn tx))
                     {:result :ok})
                   (catch Exception e
                     (cond
                       ;; not saved, but it may be later: :unavailable keeps
                       ;; the change on the client, which sends it again; a
                       ;; refusal would roll it back, losing it
                       (transient? e)
                       (do (mu/log ::change-failed :error (ex-message e))
                           {:error {:type :unavailable :message "The change could not be saved yet"}})

                       ;; refused by the tree (`refuse`): rolled back on the client
                       (:type (ex-data e))
                       (do (mu/log ::change-refused :reason (ex-message e) :data (ex-data e))
                           {:error {:type (:type (ex-data e)) :message (ex-message e)}})

                       ;; anything else would fail again, e.g. a value
                       ;; Datahike's schema refuses: rolled back too
                       :else
                       (do (mu/log ::change-failed :error (ex-message e))
                           {:error {:type :rejected :message "The change could not be saved"}}))))]
      (cb result))))

(defn- context-user
  "The user of an `:on-unavailable` context: `{:sub [client-id sub]}`, the
   client id being `user:<uid>/<client>` (see `client-id`), or nil, e.g.
   for `{:source paths}`."
  [{[cid] :sub}]
  (when (string? cid)
    (second (re-find #"^user:([^/]+)/" cid))))

(defn start
  "A `remote.sync` server for the board."
  [conn]
  (remote-sync/start
   {:registry (sync/registry {:replica        (lww/replica (assoc board/layout :actor "server"))
                              :source         #(source conn)
                              :history        (sync/memory-history {:limit 500})
                              ;; a tree or the source that cannot be read, e.g.
                              ;; the database failed: unavailable, never empty
                              :on-unavailable (fn [e context]
                                                (mu/log ::data-unavailable
                                                        :user (context-user context)
                                                        :context context
                                                        :error (ex-message e)))})
    :data     #(role-tree conn %)
    :accept   (make-accept conn)}))

(defn read-unread!
  "Read the board's source again where it could not be read, e.g. while
   the database failed, and push what changed; nothing otherwise. Run it
   periodically: until then, connected clients wait for the next change."
  [srv]
  ;; `notify!` with no changes reads only what is unread: `sync/read-unread`
  (server/notify! srv {:changes []}))

(defn projects-changed!
  "Tell `srv` that projects changed outside sync."
  [srv]
  (server/notify! srv {:changes [['?_ :projects]]}))

(defn disconnect-user!
  "Close the connections of `user-id`'s clients, e.g. when they log out or
   their session times out. Their subscriptions are detached, and a client
   reconnecting without a session is refused."
  [srv user-id]
  (let [mine? (user-clients? user-id)]
    (doseq [[cid request] (remote-sync/clients srv)
            :when (mine? cid request)]
      (remote-sync/disconnect! srv cid))))

(defn access-changed!
  "Tell `srv` that what `user-id` may see changed: their connected clients
   get fresh snapshots. A client that is not connected gets one when it
   resumes: the resume carries a digest of what a snapshot would hold under
   its tree now, and a replica that differs asks for a resync."
  [srv user-id]
  (remote-sync/resync! srv (user-clients? user-id)))
