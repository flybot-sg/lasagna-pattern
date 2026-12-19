(ns sg.flybot.flybot-site.server.system.api
  "Blog API - noun-only schema with role-based authorization.

   ## Design

   The schema is purely nouns - no verbs like create/update/delete.
   CRUD operations are expressed through pattern syntax on collections.
   Authorization is role-as-top-level: each role key contains its accessible resources.

   ## Data Structure

   | Role Key | Access   | Contents                                            |
   |----------|----------|-----------------------------------------------------|
   | :guest   | public   | {:posts read-only}                                  |
   | :member  | :member  | {:posts CRUD-own, :posts/history, :me, :me/profile} |
   | :admin   | :admin   | {:posts CRUD-any}                                   |
   | :owner   | :owner   | {:users, :users/roles}                              |

   ## Pattern-Based CRUD (role in pattern)

   ```clojure
   '{:guest {:posts ?all}}                             ; guest list
   '{:member {:posts/history {{:post/id 1} ?v}}}       ; member history
   '{:member {:posts {[nil {:post/title ..}] ?post}}}  ; member create
   '{:member {:posts {[{:post/id 1} nil] ?deleted}}}   ; member delete own
   '{:admin {:posts {[{:post/id 1} {..}] ?post}}}      ; admin update any
   '{:owner {:users ?all}}                             ; owner list users
   ```

   See remote/docs/SPECIFICATION.md for wire protocol."
  (:require
   [sg.flybot.flybot-site.server.system.db :as db]
   [sg.flybot.pullable.collection :as coll]
   [sg.flybot.pullable.collection.malli :as coll-malli]
   [sg.flybot.pullable.malli]
   [flybot.oie.authz :as oie-authz]
   [flybot.oie.core :as oie]
   [malli.core :as m]
   [malli.util :as mu]))

;;=============================================================================
;; Schema (for remote validation)
;;=============================================================================

(def ^:private public-author-schema
  "Schema for post author visible to guests (no PII)."
  (m/schema
   [:map {:doc "Public author info"}
    [:user/name {:doc "Display name"} :string]
    [:user/slug {:doc "URL-safe identifier"} :string]
    [:user/picture {:doc "Profile picture URL"} :string]]))

(def ^:private author-schema
  "Schema for post author visible to authenticated users (no Google ID)."
  (m/schema
   [:map {:doc "Author info"}
    [:user/email {:doc "User email"} :string]
    [:user/name {:doc "Display name"} :string]
    [:user/slug {:doc "URL-safe identifier"} :string]
    [:user/picture {:doc "Profile picture URL"} :string]]))

(def user-schema
  "Schema for a user (full, owner-only)."
  (m/schema
   [:map {:doc "User account"}
    [:user/id {:doc "Google user ID"} :string]
    [:user/email {:doc "User email"} :string]
    [:user/name {:doc "Display name"} :string]
    [:user/slug {:doc "URL-safe identifier"} :string]
    [:user/picture {:doc "Profile picture URL"} :string]
    [:user/roles {:doc "Granted role names"} [:set :keyword]]]))

(def post-schema
  "Schema for a single post."
  (m/schema
   [:map {:doc "Blog post"}
    [:post/id {:doc "Unique identifier"} :int]
    [:post/title {:doc "Post title"} :string]
    [:post/content {:doc "Markdown content"} :string]
    [:post/author {:doc "Author (user reference)" :optional true} [:maybe author-schema]]
    [:post/tags {:doc "List of tags"} [:vector :string]]
    [:post/pages {:doc "Page memberships" :optional true} [:vector :string]]
    [:post/featured? {:doc "Featured post" :optional true} :boolean]
    [:post/created-at {:doc "Creation timestamp"} :any]
    [:post/updated-at {:doc "Last update timestamp"} :any]]))

(def ^:private post-key
  "One post by id. A form, not m/schema, so it serializes."
  [:map {:closed true} [:post/id :int]])

(def ^:private guest-post-schema
  "Schema for a post as seen by guests (no author PII)."
  (mu/assoc post-schema :post/author [:maybe public-author-schema]))

(def version-schema
  "Schema for a historical version of a post (no author email)."
  (mu/merge
   guest-post-schema
   (m/schema
    [:map {:doc "Historical version"}
     [:version/tx {:doc "Transaction ID"} :int]
     [:version/timestamp {:doc "When this version was created"} :any]])))

(def ^:private guest-posts-schema
  "Schema for guest posts collection."
  (m/schema [:vector {:ilookup post-key} guest-post-schema]))

(def ^:private writable-post-keys
  "Fields a client may set through the API. Server-generated fields
   (:post/id, :post/author, timestamps) are excluded."
  [:post/title :post/content :post/tags :post/pages :post/featured?])

(def ^:private post-update-input
  "Input schema for post UPDATE: any subset of writable fields, nothing else."
  (-> post-schema
      (mu/select-keys writable-post-keys)
      mu/optional-keys
      mu/closed-schema))

(def ^:private post-create-input
  "Input schema for post CREATE: title and content required."
  (mu/required-keys post-update-input [:post/title :post/content]))

(def ^:private post-writes
  "Write policy for posts. Same for :member and :admin — the two differ in
   *which* posts they may touch (ownership, enforced by member-posts), not
   in which fields they may set."
  {:query  post-key
   :create post-create-input
   :update post-update-input
   :delete true})

(def ^:private posts-schema
  "Schema for posts a role reads by id and writes under `post-writes`."
  (m/schema [:vector {:ilookup (coll-malli/lookup-key-schema post-key post-writes)} post-schema]))

(def ^:private role-name-schema
  "The roles this API can grant. Anything else is a typo, not a role."
  (m/schema [:enum :member :admin :owner]))

(def ^:private role-grant-input
  "Input schema for granting a role (CREATE on :users/roles)."
  (m/schema [:map {:closed true}
             [:user/id :string]
             [:role/name role-name-schema]]))

(def ^:private role-query
  "Query schema for revoking a role (DELETE on :users/roles)."
  role-grant-input)

(def ^:private role-writes
  "Write policy for :users/roles: grant is CREATE, revoke is DELETE."
  {:query  role-query
   :create role-grant-input
   :delete true})

(def ^:private role-schema
  "A role in :users/roles."
  [:map [:role/name :keyword]])

(def ^:private role-lookup-key
  "Read key for :users/roles."
  (m/schema [:map {:closed true} [:user/id :string]]))

(def ^:private history-schema
  "Schema for post history lookup."
  (m/schema [:map-of post-key [:vector version-schema]]))

(def ^:private me-schema
  "Schema for current user info."
  (m/schema [:map
             [:email :string]
             [:name :string]
             [:picture :string]
             [:slug {:optional true} [:maybe :string]]
             [:roles [:set :keyword]]]))

(def ^:private role-detail-schema
  "Schema for a role with grant date."
  (m/schema [:map
             [:role/name :keyword]
             [:role/granted-at :any]]))

(def ^:private profile-schema
  "Schema for user profile data."
  (m/schema [:map
             [:post-count :int]
             [:revision-count :int]
             [:roles [:vector role-detail-schema]]]))

(def schema
  "Public API schema. remote refuses a pattern on a key it does not declare,
   and drops from each response the fields it does not declare.
   Role-as-top-level structure - each role key contains its accessible resources."
  {:guest (m/schema [:map
                     [:posts guest-posts-schema]])
   :member (m/schema [:maybe [:map
                              [:posts posts-schema]
                              [:posts/history history-schema]
                              [:me me-schema]
                              [:me/profile profile-schema]]])
   :admin (m/schema [:maybe [:map
                             [:posts posts-schema]]])
   :owner (m/schema [:maybe [:map
                             [:users [:vector user-schema]]
                             [:users/roles [:map-of (coll-malli/lookup-key-schema role-lookup-key role-writes)
                                            [:or [:vector role-schema] role-schema]]]]])})

(def ^:private sample-data
  "Handcrafted sample data for GET /api/_schema introspection.
   Showcases different branches: posts with/without authors, varied tags,
   featured flags, and a realistic member profile."
  {:guest
   {:posts
    [{:post/id 1
      :post/title "Getting Started with Clojure"
      :post/content "A guide to setting up your first Clojure project."
      :post/author {:user/name "Alice" :user/slug "alice"
                    :user/picture "/img/alice.png"}
      :post/tags ["clojure" "tutorial"]
      :post/featured? true
      :post/created-at "2024-01-15"
      :post/updated-at "2024-01-15"}
     {:post/id 2
      :post/title "Rich Comment Tests"
      :post/content "Tests that live next to your code."
      :post/author {:user/name "Bob" :user/slug "bob"
                    :user/picture "/img/bob.png"}
      :post/tags ["clojure" "testing"]
      :post/created-at "2024-02-10"
      :post/updated-at "2024-03-01"}
     {:post/id 3
      :post/title "Building with Pull Patterns"
      :post/content "How pull patterns unify reads and writes."
      :post/tags ["clojure" "architecture"]
      :post/featured? true
      :post/created-at "2024-03-20"
      :post/updated-at "2024-03-20"}
     {:post/id 4
      :post/title "AI-Assisted Development"
      :post/content "Using LLMs as pair-programming partners."
      :post/author {:user/name "Josh" :user/slug "josh"
                    :user/picture "/img/josh.png"}
      :post/tags ["ai" "tooling" "clojure"]
      :post/created-at "2024-04-05"
      :post/updated-at "2024-04-10"}
     {:post/id 5
      :post/title "Malli Schema Validation"
      :post/content "Declarative data validation for Clojure."
      :post/author {:user/name "Alice" :user/slug "alice"
                    :user/picture "/img/alice.png"}
      :post/tags ["clojure" "malli"]
      :post/featured? false
      :post/created-at "2024-05-12"
      :post/updated-at "2024-05-12"}]}
   :member
   {:posts
    [{:post/id 1
      :post/title "Getting Started with Clojure"
      :post/content "A guide to setting up your first Clojure project."
      :post/author {:user/email "alice@flybot.sg"
                    :user/name "Alice" :user/slug "alice"
                    :user/picture "/img/alice.png"}
      :post/tags ["clojure" "tutorial"]
      :post/featured? true
      :post/created-at "2024-01-15"
      :post/updated-at "2024-01-15"}]
    :posts/history
    {{:post/id 1}
     [{:post/id 1
       :post/title "Getting Started with Clojure"
       :post/content "A guide to setting up your first Clojure project."
       :post/author {:user/name "Alice" :user/slug "alice"
                     :user/picture "/img/alice.png"}
       :post/tags ["clojure" "tutorial"]
       :post/featured? true
       :post/created-at "2024-01-15"
       :post/updated-at "2024-01-15"
       :version/tx 1001
       :version/timestamp "2024-01-15"}]}
    :me
    {:email "alice@flybot.sg"
     :name "Alice"
     :picture "/img/alice.png"
     :slug "alice"
     :roles #{:member :admin}}
    :me/profile
    {:post-count 3
     :revision-count 7
     :roles [{:role/name :member :role/granted-at "2024-01-01"}
             {:role/name :admin :role/granted-at "2024-02-15"}]}}})

^:rct/test
(comment
  (require '[sg.flybot.pullable.impl :as pattern])

  (m/schema? post-schema) ;=> true
  (m/schema? version-schema) ;=> true
  (m/schema? (:guest schema)) ;=> true
  (m/schema? (:member schema)) ;=> true

  (m/validate [:map [:guest (:guest schema)] [:member (:member schema)]]
              sample-data) ;=> true

  (:vars ((pattern/compile-pattern '{:guest {:posts {{:post/id 1} ?p}}} {:schema schema})
          (pattern/vmr {:guest {:posts {{:post/id 1} :hit}}})))
  ;=> {'p :hit}
  (let [check (fn [ptn] (:matcher-type ((pattern/compile-pattern ptn {:schema schema})
                                        (pattern/vmr {}))))]
    [(check '{:guest {:posts {{:post/id "1"} ?p}}})
     (check '{:member {:posts/history {{:bogus 1} ?v}}})
     (check '{:owner {:users/roles {{:user/id "u1" :role/name :admin} ?r}}})])
  ;=> [:pattern :schema :schema]
  )

;;=============================================================================
;; Collection Wrappers
;;=============================================================================

(def ^:private public-author-keys
  "Author keys visible to guests (no PII)."
  [:user/name :user/slug :user/picture])

(defn- strip-author-email
  "Remove :user/email from post author for guest access."
  [post]
  (cond-> post
    (:post/author post)
    (update :post/author select-keys public-author-keys)))

(defn- public-posts
  "`posts` without author PII (:user/email), for guests. Not Mutable, so a
   write on it is refused."
  [posts]
  (reify
    clojure.lang.ILookup
    (valAt [_ query]
      (some-> (get posts query) strip-author-email))
    (valAt [this query not-found]
      (or (.valAt this query) not-found))

    clojure.lang.Seqable
    (seq [_]
      (map strip-author-email (seq posts)))

    clojure.lang.Counted
    (count [_]
      (count posts))

    coll/Wireable
    (->wire [this]
      (some-> (seq this) vec))))

(defn- public-history
  "Decorator that strips author email from history versions.
   Same reify-decorator pattern as `public-posts` — intercepts ILookup
   and applies `strip-author-email` to every version in the result."
  [history-lookup]
  (reify
    clojure.lang.ILookup
    (valAt [_ query]
      (when-let [versions (.valAt history-lookup query)]
        (mapv strip-author-email versions)))
    (valAt [this query not-found]
      (or (.valAt this query) not-found))

    coll/Wireable
    (->wire [_] nil)))

(defn- post-author-email [post]
  (get-in post [:post/author :user/email]))

(defn- owns-post? [posts user-email query]
  (when-let [post (get posts query)]
    (= (post-author-email post) user-email)))

(defn- member-posts
  "Posts a member writes as author: a create sets :post/author to
   `user-id`, an update or a delete needs a post `user-email` wrote."
  [posts user-id user-email]
  (coll/wrap-mutable posts
                     (fn [posts query value]
                       (cond
                         (nil? query) (coll/mutate! posts nil (assoc value :post/author user-id))
                         (owns-post? posts user-email query) (coll/mutate! posts query value)
                         :else {:error {:type :forbidden :message "You don't own this post"}}))))

(defn- roles-lookup
  "Each user's roles, read by {:user/id ..}. A create of
   {:user/id .. :role/name ..} grants the role, a delete of it revokes it."
  [conn]
  (coll/wrap-mutable
   (reify
     clojure.lang.ILookup
     (valAt [_ query]
       (some->> (:user/id query) (db/user-roles conn)))
     (valAt [this query not-found]
       (or (.valAt this query) not-found))

     coll/Wireable
     (->wire [_] nil))
   (fn [_ query value]
     (let [{:user/keys [id] :role/keys [name]} (or query value)]
       (coll/mutate! (db/user-roles conn id)
                     (when query {:role/name name})
                     (when value {:role/name name}))))))

;;=============================================================================
;; API Builder
;;=============================================================================

(defn- me-lookup
  "Current user info — identity fields + lazy DB lookup for :slug."
  [conn ident]
  (let [user-id (:user-id ident)]
    (coll/lookup {:email   (:user-email ident)
                  :name    (or (:user-name ident) (:user-email ident))
                  :picture (:user-picture ident)
                  :slug    (delay (:user/slug (db/get-user conn user-id)))
                  :roles   (or (:roles ident) #{})})))

(defn- profile-lookup
  "User profile data — all fields are lazy DB queries."
  [conn user-id]
  (coll/lookup {:post-count     (delay (db/count-user-posts conn user-id))
                :revision-count (delay (db/count-user-revisions conn user-id))
                :roles          (delay (db/get-user-roles-detailed conn user-id))}))

(defn- with-role
  "Return data if identity has role, error data otherwise.
   The :error value is detected by remote's :detect config,
   producing a :forbidden failure with the correct HTTP 403 status."
  [ident role data]
  (if (oie-authz/has-role? ident role)
    data
    {:error {:type :forbidden :message (str "Role " role " required")}}))

(def ^:private error-config
  "Error handling config for remote layer.
   - :detect - how to detect errors in the values a pattern reaches
   - :codes  - map error types to HTTP status codes"
  {:detect :error
   :codes {:forbidden 403
           :not-found 404
           :already-granted 422}})

(defn make-api
  "Create API function for wrap-api middleware.

   Returns (fn [ring-request] {:data ... :schema ... :errors ... :sample ...})

   Data structure (role as top-level, error map if session lacks role):
   - :guest  - always available: {:posts}
   - :member - requires :member: {:posts, :posts/history, :me, :me/profile}
   - :admin  - requires :admin: {:posts}
   - :owner  - requires :owner: {:users, :users/roles}

   All values are ILookups — DB queries only run when the pattern accesses them.
   Stable collections (posts, history, users, roles) are created once at startup."
  [{:keys [conn]}]
  (let [posts       (db/posts conn)
        guest-posts (public-posts posts)
        history     (public-history (db/post-history-lookup conn))
        users       (coll/read-only (db/users conn))
        roles       (roles-lookup conn)]
    (fn [ring-request]
      (let [ident   (oie/get-identity ring-request)
            user-id (:user-id ident)]

        {:data
         {;; Guest: always available (read-only posts only)
          :guest {:posts guest-posts}

          ;; Member: ILookups — DB calls only when pattern accesses them
          :member (with-role ident :member
                    {:posts (member-posts posts user-id (:user-email ident))
                     :posts/history history
                     :me (me-lookup conn ident)
                     :me/profile (profile-lookup conn user-id)})

          ;; Admin: CRUD any post
          :admin (with-role ident :admin
                   {:posts posts})

          ;; Owner: user management + role grant/revoke
          :owner (with-role ident :owner
                   {:users users
                    :users/roles roles})}

         :schema schema
         :errors error-config
         :sample sample-data}))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.remote :as remote])
  (def conn (db/create-conn!))
  (db/seed! conn)
  (db/create-user! conn #:user{:id "m1" :email "m@test.com" :name "M" :picture ""})
  (def api-fn (make-api {:conn conn}))
  (defn pull [roles pattern]
    (remote/execute api-fn pattern
                    {:context {::oie/identity {:user-id "m1" :user-email "m@test.com" :roles roles}}}))
  (def code (comp :code first :errors))

  ;; a role the session lacks is forbidden
  (code (pull #{} '{:member {:me ?me}})) ;=> :forbidden

  ;; a guest reads no author email, by key or in the list, and writes nothing
  [(-> (pull #{} '{:guest {:posts {{:post/id 1} {:post/author ?a}}}}) (get 'a) keys set)
   (->> (get (pull #{} '{:guest {:posts ?all}}) 'all) (mapcat (comp keys :post/author)) set)
   (code (pull #{} '{:guest {:posts {[{:post/id 1} {:post/title "X"}] ?p}}}))]
  ;=>
  [#{:user/name :user/slug :user/picture}
   #{:user/name :user/slug :user/picture}
   :schema-violation]

  ;; a member creates a post as its author, read back without the Google ID
  (def created (get (pull #{:member} '{:member {:posts {[nil {:post/title "T" :post/content "c"}] ?p}}})
                    'p))
  (:post/author created) ;=>> {:user/email "m@test.com" :user/id nil}

  ;; a member changes its own post, not one someone else wrote
  [(pull #{:member} {:member {:posts {[(select-keys created [:post/id]) {:post/title "T2"}]
                                      '{:post/title ?t}}}})
   (code (pull #{:member} '{:member {:posts {[{:post/id 1} {:post/title "Hacked"}] ?p}}}))]
  ;=> ['{t "T2"} :forbidden]

  ;; a client cannot set a field the server sets, nor a field to a wrong value
  (map #(code (pull #{:admin} {:admin {:posts {[{:post/id 1} %] '?p}}}))
       [{:post/author "m1"} {:post/id 9} {:post/created-at "x"}
        {:post/title 42} {:post/tags "clj"} {:post/featured? "yes"}])
  ;=>
  [:schema-violation :schema-violation :schema-violation
   :invalid-pattern :invalid-pattern :invalid-pattern]

  ;; an admin changes any post
  (pull #{:admin} '{:admin {:posts {[{:post/id 1} {:post/title "Edited"}] {:post/title ?t}}}})
  ;=> '{t "Edited"}

  ;; the owner grants and revokes a role, and cannot change one or grant
  ;; one that does not exist
  [(pull #{:owner} '{:owner {:users/roles {[nil {:user/id "m1" :role/name :admin}] {:role/name ?r}}}})
   (pull #{:owner} '{:owner {:users/roles {[{:user/id "m1" :role/name :admin} nil] ?ok}}})
   (code (pull #{:owner} '{:owner {:users/roles {[{:user/id "m1" :role/name :admin}
                                                  {:role/name :owner}] ?x}}}))
   (code (pull #{:owner} '{:owner {:users/roles {[nil {:user/id "m1" :role/name :root}] ?x}}}))
   (code (pull #{:owner} '{:owner {:users/roles {[nil {:user/id "m1" :role/name "admin"}] ?x}}}))]
  ;=> ['{r :admin} '{ok true} :schema-violation :invalid-pattern :invalid-pattern]

  ;; a write to a path the schema does not declare is forbidden
  (code (pull #{:member} '{:member {:secret {[nil {:x 1}] ?r}}})) ;=> :schema-violation

  (db/release-conn! conn)
  )
