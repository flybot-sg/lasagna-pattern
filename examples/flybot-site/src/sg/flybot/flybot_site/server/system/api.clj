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
   '{:guest {:posts ?all}}                       ; guest list
   '{:member {:posts/history {{:post/id 1} ?v}}} ; member history
   {:member {:posts {nil {:post/title ...}}}}    ; member create
   {:member {:posts {{:post/id 1} nil}}}         ; member delete own
   {:admin {:posts {{:post/id 1} {...}}}}        ; admin update any
   '{:owner {:users ?all}}                       ; owner list users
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

(def ^:private posts-schema
  "Schema for posts collection (list or lookup)."
  (m/schema [:vector {:ilookup post-key} post-schema]))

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
   :update post-update-input})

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
   :create role-grant-input})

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
                             [:users/roles [:map-of role-lookup-key
                                            [:vector [:map [:role/name :keyword]]]]]]])})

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
  ;=> [:schema :schema :schema]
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
  "Read-transform decorator over a read-only posts collection.
   Strips author PII (:user/email) on every read for guest access.

   The collection library provides `read-only` (restricts writes) and
   `wrap-mutable` (intercepts writes), but no built-in way to transform
   read results. A reify decorator is necessary here to intercept
   ILookup/Seqable and apply `strip-author-email` to every output,
   while delegating storage to the inner read-only collection."
  [posts]
  (let [inner (coll/read-only posts)]
    ;; Decorator: same interfaces as ReadOnly (ILookup, Seqable, Counted,
    ;; Wireable) but transforms output through strip-author-email.
    (reify
      clojure.lang.ILookup
      (valAt [_ query]
        (when-let [post (.valAt inner query)]
          (strip-author-email post)))
      (valAt [this query not-found]
        (or (.valAt this query) not-found))

      clojure.lang.Seqable
      (seq [_]
        (map strip-author-email (seq inner)))

      clojure.lang.Counted
      (count [_]
        (count inner))

      coll/Wireable
      (->wire [this]
        (some-> (seq this) vec)))))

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
  "Posts collection with ownership enforcement via wrap-mutable.
   - CREATE: sets :post/author to user-id (Datahike ref)
   - UPDATE/DELETE: only allowed if user owns the post (checked by email)"
  [posts user-id user-email]
  (coll/wrap-mutable posts
                     (fn [posts query value]
                       (cond
                         (and (nil? query) (some? value))
                         (coll/mutate! posts nil (assoc value :post/author user-id))

                         (and (some? query) (nil? value))
                         (if (owns-post? posts user-email query)
                           (coll/mutate! posts query nil)
                           {:error {:type :forbidden :message "You don't own this post"}})

                         (and (some? query) (some? value))
                         (if (owns-post? posts user-email query)
                           (coll/mutate! posts query value)
                           {:error {:type :forbidden :message "You don't own this post"}})

                         :else
                         {:error {:type :invalid-mutation :message "Invalid mutation operation"}}))))

(defn- roles-lookup
  "Mutable ILookup for role management.
   Routes to per-user role collections (db/user-roles) for CRUD.
   - GET: (get lookup {:user/id \"..\"}) => list of roles for user
   - CREATE (grant): (mutate! lookup nil {:user/id \"..\" :role/name :admin})
   - DELETE (revoke): (mutate! lookup {:user/id \"..\" :role/name :admin} nil)

   Uses direct protocol implementation rather than coll/wrap-mutable or
   coll/lookup — this is a routing layer that dispatches to per-user
   sub-collections based on the :user/id in the query. Library convenience
   functions cover single-collection cases; composite routing like this
   requires implementing the protocols directly."
  [conn]
  (reify
    clojure.lang.ILookup
    (valAt [_ query]
      (when-let [uid (:user/id query)]
        (db/user-roles conn uid)))
    (valAt [this query not-found]
      (or (.valAt this query) not-found))

    coll/Mutable
    (mutate! [_ query value]
      (cond
        ;; GRANT: nil query, value with :user/id and :role/name
        (and (nil? query) (some? value))
        (let [{:keys [user/id role/name]} value]
          (if (and id name)
            (coll/mutate! (db/user-roles conn id) nil {:role/name name})
            {:error {:type :invalid-mutation :message "Requires :user/id and :role/name"}}))

        ;; REVOKE: query with :user/id and :role/name, nil value
        (and (some? query) (nil? value))
        (let [{:keys [user/id role/name]} query]
          (if (and id name)
            (coll/mutate! (db/user-roles conn id) {:role/name name} nil)
            {:error {:type :invalid-mutation :message "Requires :user/id and :role/name"}}))

        :else
        {:error {:type :invalid-mutation :message "Invalid role operation"}}))

    coll/Wireable
    (->wire [_] nil)))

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
   - :detect - how to detect errors in mutation results
   - :codes  - map error types to HTTP status codes"
  {:detect :error
   :codes {:forbidden 403
           :not-found 404
           :invalid-mutation 422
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
        admin-posts (coll-malli/validated posts post-writes)
        history     (public-history (db/post-history-lookup conn))
        users       (coll/read-only (db/users conn))
        roles       (coll-malli/validated (roles-lookup conn) role-writes)]
    (fn [ring-request]
      (let [ident   (oie/get-identity ring-request)
            user-id (:user-id ident)]

        {:data
         {;; Guest: always available (read-only posts only)
          :guest {:posts guest-posts}

          ;; Member: ILookups — DB calls only when pattern accesses them
          :member (with-role ident :member
                    {:posts (coll-malli/validated (member-posts posts user-id (:user-email ident))
                                                  post-writes)
                     :posts/history history
                     :me (me-lookup conn ident)
                     :me/profile (profile-lookup conn user-id)})

          ;; Admin: CRUD any post
          :admin (with-role ident :admin
                   {:posts admin-posts})

          ;; Owner: user management + role grant/revoke
          :owner (with-role ident :owner
                   {:users users
                    :users/roles roles})}

         :schema schema
         :errors error-config
         :sample sample-data}))))

;;=============================================================================
;; Tests
;;=============================================================================

^:rct/test
(comment
  ;; Setup
  (def conn (db/create-conn!))
  (db/seed! conn)
  (def api-fn (make-api {:conn conn}))

  ;; Guest: can read posts via :guest
  (count (seq (get-in (api-fn {}) [:data :guest :posts]))) ;=> 12
  (:post/title (get (get-in (api-fn {}) [:data :guest :posts]) {:post/id 1})) ;=> "Welcome to Flybot"

  ;; Guest: author PII stripped (no email, no Google ID)
  (let [post (get (get-in (api-fn {}) [:data :guest :posts]) {:post/id 1})
        author (:post/author post)]
    [(some? (:user/name author))
     (nil? (:user/email author))
     (nil? (:user/id author))])
  ;=> [true true true]

  ;; Guest: PII also stripped from seq path
  (let [posts (seq (get-in (api-fn {}) [:data :guest :posts]))]
    (every? #(nil? (:user/email (:post/author %))) posts))
  ;=> true

  ;; Guest: :guest always present, other roles return :forbidden error
  (let [{:keys [data]} (api-fn {})]
    [(some? (:guest data))
     (get-in data [:member :error :type])
     (get-in data [:admin :error :type])
     (get-in data [:owner :error :type])])
  ;=> [true :forbidden :forbidden :forbidden]

  ;; Member: has :member with :posts, :posts/history, :me
  (db/create-user! conn #:user{:id "m1" :email "m@test.com" :name "M" :picture ""})
  (db/grant-role! conn "m1" :member)
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        {:keys [data]} (api-fn {::oie/identity ident})]
    [(some? (:member data))
     (some? (get-in data [:member :posts]))
     (some? (get-in data [:member :me]))
     (get-in data [:member :me :email])
     (get-in data [:admin :error :type])])
  ;=> [true true true "m@test.com" :forbidden]

  ;; Member: author email visible, Google ID still stripped
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        post (get (get-in (api-fn {::oie/identity ident}) [:data :member :posts]) {:post/id 1})
        author (:post/author post)]
    [(some? (:user/email author))
     (nil? (:user/id author))])
  ;=> [true true]

  ;; Member: can create post via :member :posts
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        {:keys [data]} (api-fn {::oie/identity ident})
        result (coll/mutate! (get-in data [:member :posts]) nil
                             {:post/title "My Post" :post/content "x" :post/tags []})]
    (:post/title result))
  ;=> "My Post"

  ;; Member: cannot update other's post
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        {:keys [data]} (api-fn {::oie/identity ident})
        result (coll/mutate! (get-in data [:member :posts]) {:post/id 1} {:post/title "Hacked"})]
    (:type (:error result)))
  ;=> :forbidden

  ;; CREATE: title and content required, nothing outside the writable set
  (m/validate (:create post-writes) {:post/title "T" :post/content "C"}) ;=> true
  (m/validate (:create post-writes) {:post/title "T"}) ;=> false
  (m/validate (:create post-writes) {:post/title "T" :post/content "C" :post/titel "typo"}) ;=> false

  ;; UPDATE: any subset of writable fields, correctly typed
  (m/validate (:update post-writes) {:post/title "T"}) ;=> true
  (m/validate (:update post-writes) {:post/tags ["a"] :post/featured? true}) ;=> true
  (m/validate (:update post-writes) {:post/title 123}) ;=> false

  ;; Server-generated fields are not writable by a client
  (m/validate (:update post-writes) {:post/id 2}) ;=> false
  (m/validate (:update post-writes) {:post/author "m1"}) ;=> false
  (m/validate (:update post-writes) {:post/created-at #inst "2020"}) ;=> false

  (m/validate (:query post-writes) {:post/id 1}) ;=> true
  (m/validate (:query post-writes) {:post/id "1"}) ;=> false
  (m/validate (:query post-writes) {:post/author "alice"}) ;=> false

  (m/validate role-lookup-key {:user/id "u1"}) ;=> true
  (m/validate role-lookup-key {:user/id "u1" :role/name :admin}) ;=> false
  (m/validate role-query {:user/id "u1"}) ;=> false
  (m/validate role-query {:user/id "u1" :role/name :admin}) ;=> true

  ;; Roles are an enum — a typo is not a role
  (m/validate role-grant-input {:user/id "u1" :role/name :admin}) ;=> true
  (m/validate role-grant-input {:user/id "u1" :role/name :superadmin}) ;=> false
  (m/validate role-grant-input {:user/id "u1" :role/name "admin"}) ;=> false
  (m/validate role-grant-input {:role/name :admin}) ;=> false

  ;; Validation sits on the collection itself, so in-process callers get it too
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member :admin :owner}}
        {:keys [data]} (api-fn {::oie/identity ident})
        invalid (fn [path q v] (:type (:error (coll/mutate! (get-in data path) q v))))]
    [(invalid [:member :posts] nil {:post/title "no content"})
     (invalid [:admin :posts] {:post/id 1} {:post/author "m1"})
     (invalid [:owner :users/roles] nil {:user/id "u" :role/name :superadmin})])
  ;=> [:invalid-mutation :invalid-mutation :invalid-mutation]

  ;; Ownership still lives in the collection wrapper, not the schema
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        {:keys [data]} (api-fn {::oie/identity ident})
        result (coll/mutate! (get-in data [:member :posts]) {:post/id 1} {:post/title "Hacked"})]
    (:type (:error result)))
  ;=> :forbidden

  ;; Valid create → partial update → delete round-trip
  (let [ident {:user-id "m1" :user-email "m@test.com" :roles #{:member}}
        {:keys [data]} (api-fn {::oie/identity ident})
        posts (get-in data [:member :posts])
        created (coll/mutate! posts nil {:post/title "V" :post/content "c"})
        updated (coll/mutate! posts {:post/id (:post/id created)} {:post/title "V2"})
        deleted (coll/mutate! posts {:post/id (:post/id created)} nil)]
    [(:post/title created) (:post/title updated) deleted])
  ;=> ["V" "V2" true]

  ;; Admin: can update any post via :admin :posts
  (db/create-user! conn #:user{:id "a1" :email "a@test.com" :name "A" :picture ""})
  (db/grant-role! conn "a1" :admin)
  (let [ident {:user-id "a1" :user-email "a@test.com" :roles #{:admin}}
        {:keys [data]} (api-fn {::oie/identity ident})
        result (coll/mutate! (get-in data [:admin :posts]) {:post/id 1} {:post/title "Admin Edit"})]
    (:post/title result))
  ;=> "Admin Edit"

  ;; Owner: has :owner with :users
  (db/create-user! conn #:user{:id "o1" :email "o@test.com" :name "O" :picture ""})
  (db/grant-role! conn "o1" :owner)
  (let [ident {:user-id "o1" :user-email "o@test.com" :roles #{:owner}}
        {:keys [data]} (api-fn {::oie/identity ident})]
    (some? (get-in data [:owner :users])))
  ;=> true

  (db/release-conn! conn))
