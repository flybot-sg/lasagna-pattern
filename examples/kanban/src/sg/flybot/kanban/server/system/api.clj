(ns sg.flybot.kanban.server.system.api
  "The pull API (`remote` `wrap-api`): who I am, and changes to projects and
   memberships. Cards are not here: they go over sync (see `system.sync`).

   | Pattern | |
   |---|---|
   | `'{:member {:me ?me}}` | identity and memberships `{project-id role}` |
   | `'{:member {:projects ?ps}}` | my projects |
   | `{:member {:projects {nil {:project/name \"X\"}}}}` | create; I become its admin |
   | `{:member {:projects {{:project/id id} {:project/name .. :project/lanes ..}}}}` | change (admin) |
   | `'{:member {:members {{:project/id id} ?ms}}}` | a project's members |
   | `{:member {:members {nil {:project/id id :user/email e :member/role r}}}}` | add (admin) |
   | `{:member {:members {{:project/id id :user/id u} {:member/role r}}}}` | change role (admin) |
   | `{:member {:members {{:project/id id :user/id u} nil}}}` | remove (admin) |
   | `'{:member {:users ?us}}` | users, to add as members |

   Every change of projects or memberships is told to the sync server, so
   boards follow at once."
  (:require
   [flybot.oie.core :as oie]
   [malli.core :as m]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.collection :as coll]
   [sg.flybot.pullable.collection.malli :as coll-malli]))

(def ^:private lanes-schema
  [:and
   [:vector {:min 1 :max 12} [:map {:closed true}
                              [:lane/id :keyword]
                              [:lane/name [:string {:min 1 :max 40}]]]]
   [:fn {:error/message "lane ids must be distinct"} #(apply distinct? (map :lane/id %))]])

(def ^:private project-writes
  {:query  [:map {:closed true} [:project/id :string]]
   :create [:map {:closed true} [:project/name [:string {:min 1 :max 100}]] [:project/lanes {:optional true} lanes-schema]]
   :update [:map {:closed true} [:project/name {:optional true} [:string {:min 1 :max 100}]] [:project/lanes {:optional true} lanes-schema]]})

(def ^:private role-schema [:enum :viewer :editor :admin])

(def ^:private member-writes
  {:query  [:map {:closed true} [:project/id :string] [:user/id :string]]
   :create [:map {:closed true} [:project/id :string] [:user/email :string] [:member/role role-schema]]
   :update [:map {:closed true} [:member/role role-schema]]})

(defn- error [type message] {:error {:type type :message message}})

(defn- admin? [conn user-id project-id]
  (= :admin (get (db/memberships @conn user-id) project-id)))

(defn- lanes-in-use
  "Lanes of `project-id` that unarchived cards are in."
  [db project-id]
  (into #{} (comp (remove :card/archived?) (map :card/lane)) (db/cards db #{project-id})))

(defn- projects
  "My projects; create one, or change one I am admin of."
  [conn srv user-id]
  (let [mine (fn [] (let [db @conn roles (db/memberships db user-id)]
                      (filterv (comp roles :project/id) (db/projects db))))]
    (coll-malli/validated
     (coll/wrap-mutable
      (reify
        clojure.lang.ILookup
        (valAt [this q] (.valAt this q nil))
        (valAt [_ q nf] (or (some #(when (= (:project/id q) (:project/id %)) %) (mine)) nf))
        clojure.lang.Seqable
        (seq [_] (seq (mine)))
        coll/Wireable
        (->wire [_] (mine)))
      (fn [_ q value]
        (cond
          (and (nil? q) (some? value))
          (let [p (db/create-project! conn user-id value)]
            (ksync/projects-changed! srv)
            p)

          (and (some? q) (some? value))
          (let [pid    (:project/id q)
                in-use (lanes-in-use @conn pid)]
            (cond
              (not (admin? conn user-id pid))
              (error :forbidden "Only a project's admins can change it")

              (and (:project/lanes value)
                   (seq (remove (set (map :lane/id (:project/lanes value))) in-use)))
              (error :invalid-mutation "A lane with cards cannot be removed")

              :else
              (let [p (db/update-project! conn pid value)]
                (ksync/projects-changed! srv)
                p)))

          :else
          (error :invalid-mutation "Projects cannot be deleted"))))
     project-writes)))

(defn- members
  "Members by project; admins add, change and remove them."
  [conn srv user-id]
  (coll-malli/validated
   (coll/wrap-mutable
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf]
        (let [pid (:project/id q)]
          (if (contains? (db/memberships @conn user-id) pid)
            (db/members @conn pid)
            nf)))
      coll/Wireable
      (->wire [_] nil))
    (fn [_ q value]
      (let [pid (or (:project/id q) (:project/id value))]
        (if-not (admin? conn user-id pid)
          (error :forbidden "Only a project's admins can change its members")
          (cond
            (and (nil? q) (some? value))
            (if-let [u (db/user-by-email @conn (:user/email value))]
              (do (db/set-member! conn pid (:user/id u) (:member/role value))
                  (ksync/access-changed! srv (:user/id u))
                  (assoc (select-keys u [:user/id :user/name :user/email]) :member/role (:member/role value)))
              (error :not-found "No user with that email has logged in yet"))

            (and (= user-id (:user/id q)) (not= :admin (:member/role value)))
            (error :invalid-mutation "Admins cannot remove or demote themselves")

            (some? value)
            (do (db/set-member! conn pid (:user/id q) (:member/role value))
                (ksync/access-changed! srv (:user/id q))
                (assoc q :member/role (:member/role value)))

            :else
            (do (db/remove-member! conn pid (:user/id q))
                (ksync/access-changed! srv (:user/id q))
                true))))))
   member-writes))

(defn- users
  "Every user, read only, listed only when a pattern reads it."
  [conn]
  (let [all (delay (db/users @conn))]
    (reify
      clojure.lang.Seqable
      (seq [_] (seq @all))
      coll/Wireable
      (->wire [_] @all))))

(def ^:private errors
  {:detect :error
   :codes  {:forbidden 403 :not-found 404 :invalid-mutation 422}})

(def schema
  {:member (m/schema [:maybe [:map
                              [:me :map]
                              [:projects [:vector :map]]
                              [:members [:map-of [:map [:project/id :string]] [:vector :map]]]
                              [:users [:vector :map]]]])})

(defn make-api
  "The `wrap-api` fn: request → `{:data :schema :errors}`."
  [{:keys [conn sync]}]
  (fn [request]
    (let [{:keys [user-id] :as ident} (oie/get-identity request)]
      {:data   {:member (if user-id
                          {:me       (coll/lookup {:id          user-id
                                                   :name        (or (:user-name ident) (:user-email ident))
                                                   :email       (:user-email ident)
                                                   :picture     (:user-picture ident)
                                                   :memberships (delay (db/memberships @conn user-id))})
                           :projects (projects conn sync user-id)
                           :members  (members conn sync user-id)
                           :users    (users conn)}
                          (error :forbidden "Log in first"))}
       :schema schema
       :errors errors})))
