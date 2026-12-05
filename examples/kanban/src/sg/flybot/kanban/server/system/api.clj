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

   A project always keeps at least one admin.

   | `'{:member {:cards/history {{:card/id id} ?events}}}` | a card's moves, with who and when |
   | `'{:member {:projects/flow {{:project/id id :days 30 :offset 480} ?flow}}}` | cards per lane per day; `:offset`: the reader's UTC offset in minutes |

   Both are read from Datahike's history, for members of the project.

   Every change of projects or memberships is told to the sync server, so
   boards follow at once."
  (:require
   [flybot.oie.core :as oie]
   [malli.core :as m]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.progress :as progress]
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
  "Lanes of `project-id` that unarchived cards are in. Only a guard for the
   UI: a card left in a removed lane (archived, or moved there meanwhile)
   shows in the first lane and stays editable, see `board/card-lane`."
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
  "Members by project; admins add, change and remove them. Changes take
   `lock`, so the checks and the write see the same memberships: two admins
   demoting each other at once cannot leave a project with none. One
   server process, as the design assumes, so a lock is enough."
  [conn srv lock user-id]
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
      (locking lock
        (let [now     @conn
              pid     (or (:project/id q) (:project/id value))
              target  (if q (:user/id q) (:user/id (db/user-by-email now (:user/email value))))
              current (when target (get (db/memberships now target) pid))
              role    (:member/role value)                ; nil: removing
              admins  (into #{} (comp (filter #(= :admin (:member/role %))) (map :user/id))
                            (db/members now pid))]
          (cond
            (not (admin? conn user-id pid))
            (error :forbidden "Only a project's admins can change its members")

            (nil? target)
            (error :not-found "No user with that email has logged in yet")

            ;; a role change or removal is of someone who is a member
            (and q (nil? current))
            (error :not-found "Not a member of this project")

            (and (= #{target} admins) (not= :admin role))
            (error :invalid-mutation "A project needs at least one admin")

            (nil? value)
            (do (db/remove-member! conn pid target)
                (ksync/access-changed! srv target)
                true)

            :else
            (do (db/set-member! conn pid target role)
                (ksync/access-changed! srv target)
                (assoc (select-keys (db/get-user now target) [:user/id :user/name :user/email])
                       :member/role role)))))))
   member-writes))

(defn- member-lookup
  "A read-only lookup: `(f query)` when `user-id` is a member of the
   project `(project-of query)` names, else nothing."
  [conn user-id project-of f]
  (reify
    clojure.lang.ILookup
    (valAt [this q] (.valAt this q nil))
    (valAt [_ q nf]
      (let [pid (project-of q)]
        (if (and pid (contains? (db/memberships @conn user-id) pid))
          (f q)
          nf)))
    coll/Wireable
    (->wire [_] nil)))

(def ^:private max-days 365)

(defn- card-history [conn user-id]
  (member-lookup conn user-id
                 #(:card/project (db/card @conn (:card/id %)))
                 #(progress/card-history @conn (:card/id %))))

(defn- project-flow [conn user-id]
  (member-lookup conn user-id
                 :project/id
                 (fn [{:keys [project/id days offset] :or {days 30 offset 0}}]
                   (progress/project-flow @conn id
                                          (max 1 (min max-days days))
                                          (max -840 (min 840 offset))
                                          (System/currentTimeMillis)))))

(def ^:private errors
  {:detect :error
   :codes  {:forbidden 403 :not-found 404 :invalid-mutation 422}})

(def schema
  {:member (m/schema [:maybe [:map
                              [:me :map]
                              [:projects [:vector :map]]
                              [:members [:map-of [:map [:project/id :string]] [:vector :map]]]
                              [:cards/history [:map-of [:map [:card/id :string]] [:vector :map]]]
                              [:projects/flow [:map-of [:map
                                                        [:project/id :string]
                                                        [:days {:optional true} :int]
                                                        [:offset {:optional true} :int]]
                                               :map]]]])})

(defn make-api
  "The `wrap-api` fn: request → `{:data :schema :errors}`."
  [{:keys [conn sync]}]
  (let [lock (Object.)]
    (fn [request]
      (let [{:keys [user-id] :as ident} (oie/get-identity request)]
        {:data   {:member (if user-id
                            {:me       (coll/lookup {:id          user-id
                                                     :name        (or (:user-name ident) (:user-email ident))
                                                     :email       (:user-email ident)
                                                     :picture     (:user-picture ident)
                                                     :memberships (delay (db/memberships @conn user-id))})
                             :projects (projects conn sync user-id)
                             :members  (members conn sync lock user-id)
                             :cards/history (card-history conn user-id)
                             :projects/flow (project-flow conn user-id)}
                            (error :forbidden "Log in first"))}
         :schema schema
         :errors errors}))))
