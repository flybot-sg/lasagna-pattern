(ns sg.flybot.kanban.server.system.db
  "The Datahike database: the source of truth.

   Users and roles are as in flybot-site. Projects, memberships and cards
   are new. Reads return plain maps shaped as the board syncs them (see
   `board/card-keys`); writes are transactions built from them."
  (:require
   [clojure.edn :as edn]
   [datahike.api :as d]
   [sg.flybot.kanban.board :as board]
   [com.brunobonacci.mulog :as mu]))

;;=============================================================================
;; Schema
;;=============================================================================

(defn- attr
  ([ident type] (attr ident type {}))
  ([ident type opts]
   (merge {:db/ident ident
           :db/valueType (keyword "db.type" (name type))
           :db/cardinality :db.cardinality/one}
          opts)))

(def schema
  [;; users, as flybot-site
   (attr :user/id :string {:db/unique :db.unique/identity})
   (attr :user/email :string {:db/unique :db.unique/identity})
   (attr :user/name :string)
   (attr :user/picture :string)
   (attr :user/roles :ref {:db/cardinality :db.cardinality/many :db/isComponent true})
   (attr :role/name :keyword)
   (attr :role/granted-at :instant)
   ;; projects; lanes are an EDN string of `[{:lane/id :lane/name}]`
   (attr :project/id :string {:db/unique :db.unique/identity})
   (attr :project/name :string)
   (attr :project/lanes :string)
   (attr :project/created-by :string)
   ;; memberships; `:member/key` is "project-id/user-id"
   (attr :member/key :string {:db/unique :db.unique/identity})
   (attr :member/project :string)
   (attr :member/user :string)
   (attr :member/role :keyword)
   ;; cards
   (attr :card/id :string {:db/unique :db.unique/identity})
   (attr :card/project :string)
   (attr :card/title :string)
   (attr :card/body :string)
   (attr :card/lane :keyword)
   (attr :card/rank :string)
   (attr :card/tags :string {:db/cardinality :db.cardinality/many})
   (attr :card/archived? :boolean)
   (attr :card/created-by :string)
   (attr :card/created-at :instant)
   (attr :card/updated-by :string)
   ;; on the transaction: who made it (see `progress`)
   (attr :tx/by :string)
   ;; connectors (see `server.connector`): config, synced and pushing are EDN
   (attr :connector/id :string {:db/unique :db.unique/identity})
   (attr :connector/project :string)
   (attr :connector/system :keyword)
   (attr :connector/config :string)
   (attr :link/key :string {:db/unique :db.unique/identity})
   (attr :link/connector :string)
   (attr :link/ref :string)
   (attr :link/card :string)
   (attr :link/synced :string)
   (attr :link/pushing :string)
   (attr :link/seen :string)
   (attr :link/remote-at :long)])

;;=============================================================================
;; Connection
;;=============================================================================

(def default-cfg
  {:store {:backend :mem :id "kanban"}
   :schema-flexibility :write
   :keep-history? true})

(defn- persistent? [cfg]
  (= :file (get-in cfg [:store :backend])))

(defn create-conn!
  "Connect to the database in `cfg`, creating it when missing. A `:mem`
   database always starts empty."
  ([] (create-conn! default-cfg))
  ([cfg]
   (when (and (d/database-exists? cfg) (not (persistent? cfg)))
     (d/delete-database cfg))
   (when-not (d/database-exists? cfg)
     (d/create-database cfg))
   (let [conn (d/connect cfg)]
     (d/transact conn schema)
     conn)))

(defn release-conn!
  [conn cfg]
  (try
    (d/release conn)
    (when-not (persistent? cfg)
      (d/delete-database cfg))
    (catch IllegalArgumentException _ nil)))

;;=============================================================================
;; Users and roles (as flybot-site)
;;=============================================================================

(defn upsert-user!
  [conn user]
  (d/transact conn [user]))

(defn- pull-by
  "Entity with `attr` = `v`, pulled with `selector`, or nil."
  [db selector attr v]
  (d/q '[:find (pull ?e sel) . :in $ sel ?a ?v :where [?e ?a ?v]] db selector attr v))

(defn get-user
  [db user-id]
  (pull-by db [:user/id :user/email :user/name :user/picture] :user/id user-id))

(defn user-by-email
  [db email]
  (when email
    (d/q '[:find (pull ?u [:user/id :user/email :user/name]) . :in $ ?e :where [?u :user/email ?e]]
         db email)))

(defn get-user-roles
  [conn user-id]
  (set (d/q '[:find [?n ...] :in $ ?uid
              :where [?u :user/id ?uid] [?u :user/roles ?r] [?r :role/name ?n]]
            @conn user-id)))

(defn grant-role!
  [conn user-id role]
  (when-not (contains? (get-user-roles conn user-id) role)
    (let [tmp (str "role-" (random-uuid))]
      (d/transact conn [{:db/id tmp :role/name role :role/granted-at (java.util.Date.)}
                        [:db/add [:user/id user-id] :user/roles tmp]]))))

;;=============================================================================
;; Projects and members
;;=============================================================================

(defn- read-project [p]
  (when (:project/id p)
    (-> p
        (update :project/lanes #(if % (edn/read-string %) board/default-lanes))
        (select-keys board/project-keys))))

(defn project
  [db project-id]
  (read-project (pull-by db [:project/id :project/name :project/lanes] :project/id project-id)))

(defn projects
  "Every project, by id."
  [db]
  (->> (d/q '[:find [(pull ?p [:project/id :project/name :project/lanes]) ...] :where [?p :project/id]] db)
       (map read-project)
       (sort-by :project/id)
       vec))

(defn memberships
  "`{project-id role}` of `user-id`."
  [db user-id]
  (into {} (d/q '[:find ?p ?r :in $ ?u
                  :where [?m :member/user ?u] [?m :member/project ?p] [?m :member/role ?r]]
                db user-id)))

(defn members
  "Members of `project-id`, with their names, by name."
  [db project-id]
  (->> (d/q '[:find ?u ?r :in $ ?p
              :where [?m :member/project ?p] [?m :member/user ?u] [?m :member/role ?r]]
            db project-id)
       (map (fn [[uid role]]
              (merge {:user/id uid :member/role role}
                     (select-keys (get-user db uid) [:user/name :user/email]))))
       (sort-by (juxt :user/name :user/id))
       vec))

(defn- member-key [project-id user-id] (str project-id "/" user-id))

(defn create-project!
  "Create a project with `user-id` as its admin. Returns the project."
  [conn user-id {:keys [project/name project/lanes]}]
  (let [id (str (random-uuid))]
    (d/transact conn [{:project/id id
                       :project/name name
                       :project/lanes (pr-str (or lanes board/default-lanes))
                       :project/created-by user-id}
                      {:member/key (member-key id user-id)
                       :member/project id
                       :member/user user-id
                       :member/role :admin}])
    (mu/log ::project-created :project id :user user-id)
    (project @conn id)))

(defn update-project!
  [conn project-id {:keys [project/name project/lanes]}]
  (d/transact conn [(cond-> {:project/id project-id}
                      name  (assoc :project/name name)
                      lanes (assoc :project/lanes (pr-str lanes)))])
  (project @conn project-id))

(defn set-member!
  [conn project-id user-id role]
  (d/transact conn [{:member/key (member-key project-id user-id)
                     :member/project project-id
                     :member/user user-id
                     :member/role role}]))

(defn remove-member!
  [conn project-id user-id]
  (d/transact conn [[:db/retractEntity [:member/key (member-key project-id user-id)]]]))

^:rct/test
(comment
  (def conn (create-conn! {:store {:backend :mem :id "db-rct"} :schema-flexibility :write :keep-history? true}))
  (upsert-user! conn {:user/id "u1" :user/email "ann@x.test" :user/name "Ann"})
  (upsert-user! conn {:user/id "u2" :user/email "bob@x.test" :user/name "Bob"})
  (def p (create-project! conn "u1" {:project/name "Kanban"}))
  (:project/name p) ;=> "Kanban"
  (map :lane/id (:project/lanes p)) ;=> [:backlog :todo :doing :review :done]
  (memberships @conn "u1") ;=> {(:project/id p) :admin}
  (set-member! conn (:project/id p) "u2" :viewer)
  (mapv (juxt :user/name :member/role) (members @conn (:project/id p))) ;=> [["Ann" :admin] ["Bob" :viewer]]
  (remove-member! conn (:project/id p) "u2")
  (memberships @conn "u2") ;=> {}
  (:user/id (user-by-email @conn "bob@x.test")) ;=> "u2"
  (release-conn! conn {:store {:backend :mem :id "db-rct"}})
  )

;;=============================================================================
;; Cards
;;=============================================================================

(def ^:private card-pull (conj board/card-keys :db/id))

(defn- read-card [c]
  (when (:card/id c)
    (cond-> (select-keys c board/card-keys)
      (:card/tags c) (update :card/tags set))))

(defn card
  [db card-id]
  (read-card (pull-by db card-pull :card/id card-id)))

(defn cards
  "Cards of the projects in `project-ids` (every project when nil), by id."
  ([db] (cards db nil))
  ([db project-ids]
   (->> (cond
          (and project-ids (empty? project-ids)) []
          project-ids
          (d/q '[:find [(pull ?c pull-expr) ...] :in $ pull-expr [?p ...]
                 :where [?c :card/project ?p]]
               db card-pull (seq project-ids))
          :else
          (d/q '[:find [(pull ?c pull-expr) ...] :in $ pull-expr :where [?c :card/id]]
               db card-pull))
        (map read-card)
        (sort-by :card/id)
        vec)))

(defn card-tx
  "Transaction data changing card `before` (nil: a new card) to `after`, at
   the attributes in `attrs` only. Tags are added and retracted one by one,
   so that concurrent changes to them both stay. `user-id` is recorded, on
   the card and on the transaction (`:tx/by`), so history knows who made
   each change."
  [user-id before after attrs]
  (let [id  (:card/id after)
        ref [:card/id id]
        by  {:db/id :db/current-tx :tx/by user-id}]
    (if (nil? before)
      [(merge (into {} (remove (comp nil? val)) after)
              {:card/created-by user-id
               :card/created-at (java.util.Date.)
               :card/updated-by user-id})
       by]
      (into [by [:db/add ref :card/updated-by user-id]]
            (mapcat (fn [k]
                      (let [old (get before k)
                            new (get after k)]
                        (cond
                          (= k :card/tags)
                          (concat (for [t (remove (set new) old)] [:db/retract ref k t])
                                  (for [t (remove (set old) new)] [:db/add ref k t]))

                          (nil? new) (when (some? old) [[:db/retract ref k old]])
                          :else      [[:db/add ref k new]]))))
            attrs))))

^:rct/test
(comment
  (card-tx "u1" nil {:card/id "c1" :card/title "T" :card/body nil} #{:card/title})
  ;=>> [{:card/id "c1" :card/title "T" :card/created-by "u1" :card/updated-by "u1"}
  ;      {:db/id :db/current-tx :tx/by "u1"}]

  (card-tx "u1" {:card/id "c1" :card/lane :todo :card/tags #{"a" "b"} :card/body "x"}
           {:card/id "c1" :card/lane :doing :card/tags #{"b" "c"}}
           [:card/lane :card/tags :card/body])
  ;=> [{:db/id :db/current-tx :tx/by "u1"}
  ;    [:db/add [:card/id "c1"] :card/updated-by "u1"]
  ;    [:db/add [:card/id "c1"] :card/lane :doing]
  ;    [:db/retract [:card/id "c1"] :card/tags "a"]
  ;    [:db/add [:card/id "c1"] :card/tags "c"]
  ;    [:db/retract [:card/id "c1"] :card/body "x"]]

  (def conn (create-conn! {:store {:backend :mem :id "card-rct"} :schema-flexibility :write :keep-history? true}))
  (d/transact conn (card-tx "u1" nil {:card/id "c1" :card/project "p" :card/title "T" :card/lane :todo
                                      :card/rank "V" :card/tags #{"a"}} nil))
  (card @conn "c1")
  ;=> {:card/id "c1" :card/project "p" :card/title "T" :card/lane :todo :card/rank "V" :card/tags #{"a"}}
  (mapv :card/id (cards @conn #{"p"})) ;=> ["c1"]
  (cards @conn #{"other"}) ;=> []
  (release-conn! conn {:store {:backend :mem :id "card-rct"}})
  )

;;=============================================================================
;; Connectors and links
;;=============================================================================

(defn- read-edn [s] (some->> s (edn/read-string {:readers {}})))

(defn- read-connector [c]
  (when (:connector/id c)
    (-> (select-keys c [:connector/id :connector/project :connector/system :connector/config])
        (update :connector/config read-edn))))

(def ^:private connector-pull [:connector/id :connector/project :connector/system :connector/config])

(defn connector [db connector-id]
  (read-connector (pull-by db connector-pull :connector/id connector-id)))

(defn connectors
  "Every connector, or those of `project-id`."
  ([db] (->> (d/q '[:find [(pull ?c pull-expr) ...] :in $ pull-expr :where [?c :connector/id]]
                  db connector-pull)
             (map read-connector) (sort-by :connector/id) vec))
  ([db project-id] (filterv #(= project-id (:connector/project %)) (connectors db))))

(defn create-connector!
  "Add a connector of `system` to `project-id`, with id `:connector/id` (by
   default a new one). Returns it."
  [conn {:keys [connector/id connector/project connector/system connector/config]}]
  (let [id (or id (str (random-uuid)))]
    (d/transact conn [{:connector/id id :connector/project project :connector/system system
                       :connector/config (pr-str (or config {}))}])
    (mu/log ::connector-created :connector id :project project :system system)
    (connector @conn id)))

(defn set-connector-config!
  "Replace the config of connector `connector-id`. Returns it."
  [conn connector-id config]
  (d/transact conn [{:connector/id connector-id :connector/config (pr-str (or config {}))}])
  (connector @conn connector-id))

(defn- link-key [connector-id ref] (str connector-id "|" ref))

(def ^:private link-pull [:link/connector :link/ref :link/card :link/synced :link/pushing :link/seen :link/remote-at])

(defn- read-link [l]
  (when (:link/ref l)
    (cond-> (update (select-keys l link-pull) :link/synced read-edn)
      (:link/pushing l) (update :link/pushing read-edn)
      (:link/seen l)    (update :link/seen read-edn))))

(defn link
  "Link `ref` of connector `connector-id`, or nil."
  [db connector-id ref]
  (read-link (pull-by db link-pull :link/key (link-key connector-id ref))))

(defn links
  "The links of connector `connector-id`."
  [db connector-id]
  (->> (d/q '[:find [(pull ?l pull-expr) ...] :in $ pull-expr ?c :where [?l :link/connector ?c]]
            db link-pull connector-id)
       (map read-link) (sort-by :link/ref) vec))

(defn save-link!
  "Write `link` of `connector-id`: its card, what is synced and pushing, and
   the external item last seen, its time and fields. A nil `:link/pushing`,
   `:link/seen` or `:link/remote-at` is retracted."
  [conn connector-id {:keys [link/ref link/card link/synced link/pushing link/seen link/remote-at]}]
  (let [k   (link-key connector-id ref)
        old (link @conn connector-id ref)]
    (d/transact conn (cond-> [(cond-> {:link/key k :link/connector connector-id :link/ref ref
                                       :link/card card :link/synced (pr-str (or synced {}))}
                                pushing   (assoc :link/pushing (pr-str pushing))
                                seen      (assoc :link/seen (pr-str seen))
                                remote-at (assoc :link/remote-at remote-at))]
                       (and (nil? pushing) (:link/pushing old))
                       (conj [:db.fn/retractAttribute [:link/key k] :link/pushing])
                       (and (nil? seen) (:link/seen old))
                       (conj [:db.fn/retractAttribute [:link/key k] :link/seen])
                       (and (nil? remote-at) (:link/remote-at old))
                       (conj [:db.fn/retractAttribute [:link/key k] :link/remote-at])))))

(defn delete-link! [conn connector-id ref]
  (d/transact conn [[:db/retractEntity [:link/key (link-key connector-id ref)]]]))

(defn delete-connector!
  "Remove connector `connector-id` and its links. Its cards stay."
  [conn connector-id]
  (d/transact conn (into [[:db/retractEntity [:connector/id connector-id]]]
                         (map (fn [l] [:db/retractEntity [:link/key (link-key connector-id (:link/ref l))]]))
                         (links @conn connector-id)))
  (mu/log ::connector-deleted :connector connector-id))

^:rct/test
(comment
  (def conn (create-conn! {:store {:backend :mem :id "db-connector-rct"} :schema-flexibility :write :keep-history? true}))
  (def c (create-connector! conn {:connector/project "p" :connector/system :fake :connector/config {:repo "o/r"}}))
  (dissoc c :connector/id) ;=> {:connector/project "p" :connector/system :fake :connector/config {:repo "o/r"}}
  (mapv :connector/id (connectors @conn "p")) ;=> [(:connector/id c)]
  (:connector/config (set-connector-config! conn (:connector/id c) {:repo "o/s"})) ;=> {:repo "o/s"}
  (connectors @conn "q") ;=> []

  (def cid (:connector/id c))
  (save-link! conn cid {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "T"}
                        :link/pushing {:card/title "U"} :link/seen {:card/title "T"} :link/remote-at 5})
  (dissoc (link @conn cid "o/r#1") :link/connector)
  ;=> {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "T"} :link/pushing {:card/title "U"}
  ;    :link/seen {:card/title "T"} :link/remote-at 5}
  ;; nil clears
  (save-link! conn cid {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "U"}})
  (dissoc (link @conn cid "o/r#1") :link/connector) ;=> {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "U"}}
  (link @conn cid "o/r#2") ;=> nil

  (delete-connector! conn cid)
  [(connector @conn cid) (links @conn cid)] ;=> [nil []]
  (release-conn! conn {:store {:backend :mem :id "db-connector-rct"}})
  )
