(ns sg.flybot.flybot-site.server.system.db.post
  "Posts DataSource implementation.

   Implements DataSource for CRUD operations on blog posts using Datahike.
   Handles featured post logic (at most one featured per page) and post history."
  (:require
   [datahike.api :as d]
   [sg.flybot.lasagna.collection :as coll]
   [com.brunobonacci.mulog :as mu]))

;;=============================================================================
;; Entity Conversion
;;=============================================================================

(def ^:private post-attr-keys
  "Post attribute keys (namespaced)."
  [:post/id :post/title :post/content :post/author :post/tags :post/pages :post/created-at :post/updated-at :post/featured?])

(def ^:private user-display-keys
  "User keys needed for post author display."
  [:user/email :user/name :user/slug :user/picture])

(defn- normalize-user-for-post
  "Normalize Datahike user entity to consistent map for embedding in post."
  [entity]
  (when entity
    (select-keys entity user-display-keys)))

(defn- normalize-post
  "Normalize Datahike post entity to consistent map.
   Expands :post/author ref to user map."
  [entity]
  (when entity
    (-> (select-keys entity post-attr-keys)
        (cond-> (:post/author entity)  (update :post/author normalize-user-for-post))
        (cond-> (set? (:post/tags entity))  (update :post/tags vec))
        (cond-> (set? (:post/pages entity)) (update :post/pages vec)))))

(defn- prepare-post-for-db
  "Prepare post data for Datahike transaction.
   Converts tags to set, author user-id to lookup ref."
  [m]
  (-> (select-keys m post-attr-keys)
      (cond-> (contains? m :post/tags)  (update :post/tags set))
      (cond-> (contains? m :post/pages) (update :post/pages set))
      (cond-> (and (contains? m :post/author) (string? (:post/author m)))
        (update :post/author (fn [v] [:user/id v])))))

;;=============================================================================
;; DataSource Implementation
;;=============================================================================

(defn- next-id [conn]
  (inc (or (d/q '[:find (max ?id) . :where [_ :post/id ?id]] (d/history @conn)) 0)))

(defn- now [] (java.util.Date.))

(defn- find-by [conn query]
  (let [[k v] (first query)]
    (d/q `[:find (~'pull ~'?e [~'* {:post/author [~'*]}]) ~'.
           :in ~'$ ~'?v
           :where [~'?e ~k ~'?v]]
         @conn v)))

(defn- post-eid
  "The entity id of the post with this :post/id in db, nil if there is none."
  {:examples {[[[7 :post/id 1] [8 :post/id 2]] 2] 8
              [[[7 :post/id 1]] 2] nil
              [[] 1] nil}}
  [db post-id]
  (d/q '[:find ?e . :in $ ?id :where [?e :post/id ?id]] db post-id))

(defn- unfeature-tx
  "Transaction data that un-features those of the posts that are in db.
   Called within the transaction, so that a post that has vanished is left out."
  {:examples {[[[7 :post/id 1] [8 :post/id 2]] [1 2]]
                [[:db/add 7 :post/featured? false]
                 [:db/add 8 :post/featured? false]]
              [[[8 :post/id 2]] [1 2]] [[:db/add 8 :post/featured? false]]
              [[] [1]] []
              [[[7 :post/id 1]] []] []}}
  [db post-ids]
  (into []
        (comp (keep #(post-eid db %))
              (map #(vector :db/add % :post/featured? false)))
        post-ids))

(defn- unfeature-siblings!
  "When a post becomes featured, un-feature other featured posts that share
   any of its pages. Ensures at most one featured (hero) post per page.
   One that vanishes before it is un-featured is passed over."
  [conn post-id post-pages]
  (when (seq post-pages)
    (let [siblings (d/q '[:find [?id ...] :in $ ?self-id [?page ...] :where
                          [?e :post/featured? true] [?e :post/id ?id]
                          [(not= ?id ?self-id)] [?e :post/pages ?page]]
                        @conn
                        post-id
                        post-pages)]
      (when (seq siblings)
        (d/transact conn [[:db.fn/call unfeature-tx siblings]])
        (mu/log ::unfeature-siblings :post-id post-id :unfeatured siblings)))))

(defn- update-tx
  "Transaction data that sets exactly the fields in updates on the post entity eid.
   A cardinality-many field that is given is replaced whole: its values are
   retracted as they stand when the transaction is written, not as read before."
  {:examples {[7 {:post/id 1 :post/title "T"}] [{:post/id 1 :post/title "T"}]
              [7 {:post/id 1 :post/tags #{"from-b"}}]
                [[:db.fn/retractAttribute 7 :post/tags]
                 {:post/id 1 :post/tags #{"from-b"}}]
              [7 {:post/id 1 :post/tags #{}}] [[:db.fn/retractAttribute 7
                                                :post/tags]
                                               {:post/id 1 :post/tags #{}}]
              [7 {:post/id 1 :post/tags #{"a"} :post/pages #{"home"}}]
                [[:db.fn/retractAttribute 7 :post/tags]
                 [:db.fn/retractAttribute 7 :post/pages]
                 {:post/id 1 :post/tags #{"a"} :post/pages #{"home"}}]}}
  [eid updates]
  (conj (into []
              (comp (filter #(contains? updates %))
                    (map #(vector :db.fn/retractAttribute eid %)))
              [:post/tags :post/pages])
        updates))

(defn- update-existing-tx
  "Transaction data that sets the fields in updates on the post in db that has
   their :post/id; empty if there is none, so that an update never creates a post.
   Called within the transaction, so that db is as it stands when it is written."
  {:examples {[[[7 :post/id 1]] {:post/id 1 :post/title "T"}]
                [{:post/id 1 :post/title "T"}]
              [[[7 :post/id 1]] {:post/id 1 :post/tags #{"new"}}]
                [[:db.fn/retractAttribute 7 :post/tags]
                 {:post/id 1 :post/tags #{"new"}}]
              [[[8 :post/id 2]] {:post/id 1 :post/tags #{"from-b"}}] []
              [[] {:post/id 1}] []}}
  [db updates]
  (if-let [eid (post-eid db (:post/id updates))]
    (update-tx eid updates)
    []))

(defn- create-post!
  "Writes a new post of data and answers it as it is read back."
  [conn data]
  (let [ts (now)
        entity (merge (prepare-post-for-db data)
                      {:post/id (next-id conn)
                       :post/created-at ts
                       :post/updated-at ts})]
    (d/transact conn [entity])
    (when (:post/featured? entity)
      (unfeature-siblings! conn (:post/id entity) (:post/pages entity)))
    (mu/log ::db-create :entity :post :id (:post/id entity))
    ;; Re-fetch to get expanded author
    (normalize-post (find-by conn {:post/id (:post/id entity)}))))

(defn- lost-edit-answer
  "The answer to an edit of a post that is not there, by the post that was deleted:
   an error that says so, or nil if there never was one. The error has the post as
   ::deleted-post in its metadata, for who must know whose it was; it is not in
   the error itself, which goes to the editor."
  {:examples
     {;; deleted meanwhile
      [{:post/id 1 :post/author {:user/email "a@x"}}]
        (fn [answer]
          (and
            (=
              {::coll/error
                 {:type :not-found
                  :message
                    "The post was deleted meanwhile. Your edit was not saved."}}
              answer)
            (= {::deleted-post {:post/id 1 :post/author {:user/email "a@x"}}}
               (meta answer))))
      ;; never there
      [nil] nil}}
  [post]
  (when post
    (with-meta (coll/error
                 :not-found
                 "The post was deleted meanwhile. Your edit was not saved.")
      {::deleted-post post})))

(defn- featured-on
  "The pages that an edit with updates makes post the featured one of: those it is
   given, or else those it has; nil if the edit does not feature it."
  {:examples {[{:post/featured? true :post/pages #{"home"}}
               {:post/id 1 :post/pages ["blog"]}]
                #{"home"}
              ;; the pages are not edited
              [{:post/featured? true} {:post/id 1 :post/pages ["blog"]}]
                ["blog"]
              [{:post/featured? true} {:post/id 1}] nil
              ;; not featured by this edit
              [{:post/featured? false :post/pages #{"home"}} {:post/id 1}] nil
              [{} {:post/id 1 :post/pages ["blog"]}] nil}}
  [updates post]
  (when (:post/featured? updates)
    (or (:post/pages updates) (:post/pages post))))

(defn- deletion
  "The last deletion in history of a post that query found until then, as
   [transaction entity-id]; nil if there is none. Like a fetch, it goes by the
   first field of query. A value that an edit replaced is no deletion: only with
   the post itself is its :post/id retracted in the same transaction."
  {:examples
     {[[[7 :post/id 1 10 true] [7 :post/id 1 12 false]] {:post/id 1}] [12 7]
      ;; by another field than the id
      [[[7 :post/id 1 10 true] [7 :post/title "A" 10 true]
        [7 :post/id 1 12 false] [7 :post/title "A" 12 false]] {:post/title "A"}]
        [12 7]
      ;; renamed, and still there
      [[[7 :post/id 1 10 true] [7 :post/title "A" 10 true]
        [7 :post/title "A" 11 false] [7 :post/title "B" 11 true]]
       {:post/title "A"}]
        nil
      ;; of several, the last
      [[[7 :post/id 1 12 false] [7 :post/title "A" 12 false]
        [8 :post/id 2 14 false] [8 :post/title "A" 14 false]] {:post/title "A"}]
        [14 8]
      ;; there, never there, and nothing asked for
      [[[7 :post/id 1 10 true]] {:post/id 1}] nil
      [[] {:post/id 1}] nil
      [[[7 :post/id 1 12 false]] {:post/id nil}] nil
      [[[7 :post/id 1 12 false]] {}] nil}}
  [history query]
  (let [[k v] (first query)]
    (when (and k (some? v))
      (->> (d/q `[:find ~'?tx ~'?e :in ~'$ ~'?v :where
                  [~'?e ~k ~'?v ~'?tx false] [~'?e :post/id ~'_ ~'?tx false]]
                history
                v)
           (sort-by first)
           last))))

(defn- deleted-post
  "Reads the post that query found until it was deleted, as it was just before
   that; nil if there never was one, or if a post with its :post/id is there again."
  [conn query]
  (let [db @conn]
    (when-let [[tx eid] (deletion (d/history db) query)]
      (let [post (normalize-post
                   (d/pull (d/as-of db (dec tx)) '[* {:post/author [*]}] eid))]
        (when-not (post-eid db (:post/id post)) post)))))

(defn- update-post!
  "Writes the edit data to the post that query finds in source, and answers the
   post as it is read back. Where the post is not there, before the write or when
   it is written, nothing is written and the answer is that of lost-edit-answer."
  [{:keys [conn] :as source} query data]
  (if-let [{:post/keys [id] :as post} (coll/fetch source query)]
    (let [updates (merge (prepare-post-for-db data)
                         {:post/id id :post/updated-at (now)})
          {:keys [db-after]}
            (d/transact conn [[:db.fn/call update-existing-tx updates]])]
      ;; Not there after the write: it was gone, and nothing was written
      (if (post-eid db-after id)
        (do (unfeature-siblings! conn id (featured-on updates post))
            (mu/log ::db-update :entity :post :id id)
            (coll/fetch source {:post/id id}))
        (lost-edit-answer (deleted-post conn {:post/id id}))))
    (lost-edit-answer (deleted-post conn query))))

(defrecord PostsDataSource [conn]
  coll/DataSource
    (fetch [_ query]
      (try (mu/log ::db-fetch :entity :post :id (:post/id query))
           (normalize-post (find-by conn query))
           (catch Exception e
             (mu/log ::db-fetch-error :query query :error (ex-message e))
             (throw e))))
    (list-all [_]
      (try (mu/log ::db-list-all :entity :post)
           (->> (d/q '[:find [(pull ?e [* {:post/author [*]}]) ...] :where
                       [?e :post/id _]]
                     @conn)
                (map normalize-post)
                (sort-by :post/created-at #(compare %2 %1)))
           (catch Exception e
             (mu/log ::db-list-all-error :error (ex-message e))
             (throw e))))
    (create! [_ data]
      (try (create-post! conn data)
           (catch Exception e
             (mu/log ::db-create-error :data data :error (ex-message e))
             (throw e))))
    (update! [this query data]
      (try (update-post! this query data)
           (catch Exception e
             (mu/log ::db-update-error
                     :query query
                     :data data
                     :error (ex-message e))
             (throw e))))
    (delete! [this query]
      (try (if-let [post (coll/fetch this query)]
             (let [eid (d/q '[:find ?e . :in $ ?id :where [?e :post/id ?id]]
                            @conn
                            (:post/id post))]
               (d/transact conn [[:db/retractEntity eid]])
               (mu/log ::db-delete :entity :post :id (:post/id post))
               true)
             false)
           (catch Exception e
             (mu/log ::db-delete-error :query query :error (ex-message e))
             (throw e)))))

;;=============================================================================
;; History Query
;;=============================================================================

(defn- find-by-at
  "Find entity by query at a specific database state."
  [db query]
  (let [[k v] (first query)]
    (d/q `[:find (~'pull ~'?e [~'* {:post/author [~'*]}]) ~'.
           :in ~'$ ~'?v
           :where [~'?e ~k ~'?v]]
         db v)))

(defn post-history
  "Get all historical versions of a post by ID.
   Returns list of {:version/tx, :version/timestamp, :post/*} maps sorted newest first.
   Takes a db value (not conn) to ensure consistent view.
   Scopes to the current entity to exclude history from deleted posts
   that previously held the same :post/id."
  [db post-id]
  (mu/log ::post-history-start :post-id post-id)
  (when-let [current-eid (d/q '[:find ?e . :in $ ?id :where [?e :post/id ?id]] db post-id)]
    (let [history-db (d/history db)
          ;; Find all transactions that touched this entity's content or title
          txs (d/q '[:find ?tx ?inst
                     :in $ ?eid
                     :where
                     (or [?eid :post/content _ ?tx true]
                         [?eid :post/title _ ?tx true])
                     [?tx :db/txInstant ?inst]]
                   history-db current-eid)]
      (mu/log ::post-history-found :post-id post-id :tx-count (count txs))
      (let [sorted (->> txs (sort-by second) reverse)]
        (->> (rest sorted) ;; drop current version — history is previous versions only
             (map (fn [[tx inst]]
                    (let [db-at (d/as-of db tx)
                          post (normalize-post (find-by-at db-at {:post/id post-id}))]
                      (assoc post
                             :version/tx tx
                             :version/timestamp inst)))))))))

;;=============================================================================
;; History Lookup (ILookup for API)
;;=============================================================================

(defn post-history-lookup
  "Create an ILookup for post history queries.
   Implements Wireable to serialize as nil (lazy lookup, not enumerable)."
  [conn]
  (reify
    clojure.lang.ILookup
    (valAt [_ query]
      (when-let [post-id (:post/id query)]
        (mu/log ::history-lookup :post-id post-id)
        (let [result (post-history @conn post-id)]
          (mu/log ::history-lookup-result :post-id post-id :count (count result))
          result)))
    (valAt [this query not-found]
      (or (.valAt this query) not-found))

    coll/Wireable
    (->wire [_] nil)))

;;=============================================================================
;; Collection Constructor
;;=============================================================================
(defn posts
  "Create a posts collection for the given Datahike connection.
   When a post is marked featured, other featured posts sharing a page are un-featured.
   An update of a post that was deleted meanwhile writes nothing and answers a
   :not-found error as a value, which says that the edit was not saved. Its
   metadata has the post as it last was, with its author, as ::deleted-post.
   An update of a post that was never there answers nil."
  ([conn] (posts conn {}))
  ([conn {:keys [indexes] :or {indexes #{#{:post/id}}} :as opts}]
   (coll/collection (->PostsDataSource conn)
                    (assoc opts
                      :id-key :post/id
                      :indexes indexes))))
