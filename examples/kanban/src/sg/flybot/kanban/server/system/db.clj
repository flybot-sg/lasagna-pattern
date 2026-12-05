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
   (attr :tx/by :string)])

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
