(ns sg.flybot.flybot-site.ui.core.db
  "Application state — pure db -> db updater functions.

   Every function takes db (and optional args) and returns the new db.
   No effect maps — effects are declared in views and executed by dispatch!."
  (:require [clojure.string :as str]))

;;=============================================================================
;; State Shape
;;=============================================================================

(def page-order
  "Ordered list of pages for navigation tabs."
  ["Home" "About" "Apply"])

(def pages
  "Set of page names (get nav tabs, hero post, different styling)."
  (set page-order))

(def initial-state
  {:view :list        ; :list | :detail | :edit | :new | :history | :history-detail | :profile
   :posts []          ; full posts from list (content included)
   :selected-id nil
   :selected-post nil ; full post (from :posts cache or detail fetch fallback)
   :loading? false
   :error nil          ; {:message "..." :retryable? bool} or nil
   :form {:title "" :content "" :tags "" :pages #{} :featured? false}
   :history []
   :history-version nil
   :profile-data nil   ; {:post-count :revision-count :roles}
   :admin-users nil    ; [{:user/id :user/name :user/roles ...}] for owner management
   :tag-filter "Home" ; nil = show all posts, string = filter by tag or page
   :author-filter nil ; nil = show all, {:slug "..." :name "..."} = filter by author
   :user nil          ; {:email :name :picture :roles :slug} when logged in
   :mobile-nav-open? false  ; mobile navigation drawer state
   :toasts []         ; [{:id :type :title :message} ...] active toast notifications
   :toast-counter 0  ; auto-increment ID for toasts
   :version nil})    ; app version from meta tag (e.g. "0.1.10")

;;=============================================================================
;; Error Classification
;;=============================================================================

(def ^:private error-messages
  "Human-readable messages for error codes."
  {:forbidden "You don't have permission to do that."
   :not-found "The requested item was not found."
   :already-granted "Role is already assigned."
   :invalid-pattern "Invalid data format."
   :schema-violation "This action or field is not allowed."
   :network "Unable to connect. Please check your connection."
   :unknown "An unexpected error occurred."})

(def ^:private retryable-codes
  "Error codes that indicate retryable errors."
  #{:network :execution-error})

(defn- retryable-status?
  [status]
  (and (number? status) (>= status 500)))

(defn- retryable-error-pattern?
  [s]
  (let [lc (some-> s str/lower-case)]
    (boolean
     (and lc
          (or (str/includes? lc "failed to fetch")
              (str/includes? lc "networkerror")
              (str/includes? lc "network error")
              (str/includes? lc "http 5")
              (str/includes? lc "500"))))))

(defn classify-error
  "Classify error into {:message ... :retryable? ... :type ...}"
  {:examples {[{:code :forbidden :reason "You don't own this post" :status 403}]
                (partial =
                         {:message "You don't own this post"
                          :retryable? false
                          :type :forbidden})}}
  [error]
  (cond (and (map? error) (:code error))
          (let [{:keys [code reason status]} error
                retryable? (or (contains? retryable-codes code)
                               (retryable-status? status))]
            {:message (or reason (get error-messages code) (name code))
             :retryable? retryable?
             :type code})
        (string? error) (let [retryable? (retryable-error-pattern? error)]
                          {:message (if retryable?
                                      "Unable to connect. Please try again."
                                      error)
                           :retryable? retryable?
                           :type (if retryable? :network :unknown)})
        (map? error) (let [raw (or (:message error) (:error error) (str error))
                           retryable? (retryable-error-pattern? raw)]
                       {:message (if retryable?
                                   "Unable to connect. Please try again."
                                   (or raw "An error occurred."))
                        :retryable? retryable?
                        :type (if retryable? :network :unknown)})
        :else {:message "An error occurred." :retryable? false :type :unknown}))

;;=============================================================================
;; Selectors
;;=============================================================================

(defn- sort-by-date
  [posts]
  (sort-by :post/created-at #(compare %2 %1) posts))

(defn filtered-posts
  "Filter posts for list view by author, tag, page, or featured."
  {:examples {[{:posts [{:post/id 1}] :tag-filter nil}] (partial =
                                                                 [{:post/id 1}])
              [{:posts [{:post/id 1 :post/tags ["clojure"]}
                        {:post/id 2 :post/tags ["java"]}]
                :tag-filter "clojure"}]
                (partial = [{:post/id 1 :post/tags ["clojure"]}])
              [{:posts [{:post/id 1 :post/pages ["Home"]}
                        {:post/id 2 :post/tags ["clojure"]}]
                :tag-filter "Home"}]
                (partial = [{:post/id 1 :post/pages ["Home"]}])
              [{:posts [{:post/id 1 :post/author {:user/slug "bob"}}
                        {:post/id 2 :post/author {:user/slug "jane"}}]
                :author-filter {:slug "bob"}
                :tag-filter nil}]
                (partial = [{:post/id 1 :post/author {:user/slug "bob"}}])}}
  [{:keys [posts tag-filter author-filter]}]
  (->> (cond author-filter (filter #(= (get-in % [:post/author :user/slug])
                                       (:slug author-filter))
                             posts)
             (= tag-filter "featured") (filter :post/featured? posts)
             (and tag-filter (contains? pages tag-filter))
               (filter #(some #{tag-filter} (:post/pages %)) posts)
             tag-filter (filter #(some #{tag-filter} (:post/tags %)) posts)
             :else posts)
       sort-by-date))

(defn hero-post
  "Get the featured post from filtered posts (for page mode hero display)."
  [posts]
  (first (filter :post/featured? posts)))

(defn non-hero-posts
  "Get posts excluding the hero (featured) post."
  [posts]
  (remove :post/featured? posts))

(defn page-mode?
  "Is the current view showing a page (tag-filter is a page name)?"
  {:examples {[{:tag-filter "Home"}] true
              [{:tag-filter "clojure"}] false
              [{:tag-filter nil}] false}}
  [{:keys [tag-filter]}]
  (boolean (and tag-filter (contains? pages tag-filter))))

(defn author-mode?
  "Is the current view showing posts by a specific author?"
  [{:keys [author-filter]}]
  (some? author-filter))

(defn- parse-tags
  [s]
  (->> (str/split s #",")
       (map str/trim)
       (remove empty?)
       vec))

(defn strip-frontmatter
  "Remove YAML/TOML frontmatter (--- or ***) from markdown content."
  {:examples {["---\nauthor: Bob\n---\n\nHello"] "Hello"
              ["***\nauthor: Bob\n***\n\nHello"] "Hello"
              ["Just content"] "Just content"
              [nil] ""}}
  [content]
  (if (and (string? content) (re-find #"^(?:---|\*\*\*)\s*\n" content))
    (if-let [match (re-find #"(?s)^(?:---|\*\*\*)\s*\n.*?\n(?:---|\*\*\*)\s*\n?"
                            content)]
      (str/trim (subs content (count match)))
      content)
    (or content "")))

(defn- has-h1?
  [content]
  (boolean (and (string? content)
                (re-find #"(?m)^# " content))))

(defn- demote-headings
  [content]
  (if (has-h1? content)
    (str/replace content #"(?m)^(#{1,5}) " "$1# ")
    content))

(defn- tags->string
  [tags]
  (if (seq tags)
    (str/join ", " tags)
    ""))

(defn logged-in?
  {:examples {[{:user nil}] false [{:user {:email "t@t.com"}}] true}}
  [{:keys [user]}]
  (some? user))

(defn can-edit?
  "Can the current user edit/create/delete posts?"
  {:examples {[{:user {:roles #{}}}] false [{:user {:roles #{:member}}}] true}}
  [{:keys [user]}]
  (boolean (some #{:member :admin :owner} (:roles user))))

(defn can-edit-post?
  "Can the current user edit this specific post?"
  {:examples {[{:user nil} {:post/author {:user/slug "a"}}] false
              [{:user {:roles #{:admin}}} {:post/author {:user/slug "a"}}] true
              ;; no slug on either side is no match
              [{:user {:roles #{:member}}} {:post/author {}}] false}}
  [db post]
  (let [user (:user db)
        roles (or (:roles user) #{})
        author-slug (get-in post [:post/author :user/slug])]
    (boolean (and user
                  (or (some #{:admin :owner} roles)
                      (and author-slug (= author-slug (:slug user))))))))

(defn admin-or-owner?
  "Is the current user an admin or owner?"
  {:examples {[{:user {:roles #{:admin}}}] true
              [{:user {:roles #{:member}}}] false}}
  [{:keys [user]}]
  (boolean (some #{:admin :owner} (:roles user))))

(defn form->post-data
  "The fields of the form that the user may set."
  [{:keys [form] :as db}]
  (cond-> {:post/title (:title form)
           :post/content (demote-headings (:content form))
           :post/tags (parse-tags (:tags form))}
    (admin-or-owner? db) (assoc :post/featured? (boolean (:featured? form))
                                :post/pages (vec (:pages form)))))

;;=============================================================================
;; State Transitions (pure db -> db updaters)
;;=============================================================================

;; --- Loading & Errors ---

(defn set-loading [db]
  (assoc db :loading? true :error nil))

(defn set-error [db error]
  (assoc db :loading? false :error (classify-error error)))

(defn clear-error [db]
  (assoc db :error nil))

;; --- Init (combined posts + auth) ---

(defn init-fetched [db result]
  (-> db
      (assoc :posts (get result 'posts) :loading? false)
      (cond-> (get result 'user) (assoc :user (get result 'user)))))

;; --- Post Detail ---

(defn select-post-start [db id]
  (let [cached (first (filter #(= (:post/id %) id) (:posts db)))]
    (-> db
        (assoc :view :detail :selected-id id)
        (cond->
         (not= id (:selected-id db)) (assoc :history [])
         cached       (assoc :selected-post cached :loading? false)
         (not cached) (assoc :selected-post nil :loading? true)))))

(defn post-detail-fetched [db result]
  (-> db
      (assoc :selected-post (get result 'post) :loading? false)
      (assoc :history (or (get result 'versions) []))))

;; --- Form ---

(defn update-form [db field value]
  (assoc-in db [:form field] value))

(defn toggle-form-page [db page]
  (update-in db [:form :pages] #(let [ps (or % #{})]
                                  (if (contains? ps page) (disj ps page) (conj ps page)))))

(defn clear-form [db]
  (assoc db :form {:title "" :content "" :tags "" :pages #{} :featured? false}))

;; --- Mutation Responses ---

(defn post-created [db post]
  (-> db
      (update :posts conj post)
      (assoc :view :list :loading? false)
      clear-form))

(defn post-updated [db post]
  (let [id (:post/id post)]
    (-> db
        (update :posts (fn [posts] (mapv #(if (= (:post/id %) id) post %) posts)))
        (assoc :view :list :loading? false)
        clear-form)))

(defn post-deleted [db post-id]
  (-> db
      (update :posts (fn [posts] (filterv #(not= (:post/id %) post-id) posts)))
      (assoc :view :list :loading? false)))

;; --- Edit ---

(defn edit-from-full-post [db post]
  (assoc db
         :view :edit
         :selected-id (:post/id post)
         :form {:title (:post/title post "")
                :content (strip-frontmatter (:post/content post))
                :tags (tags->string (:post/tags post))
                :pages (set (:post/pages post))
                :featured? (boolean (:post/featured? post))}))

;; --- Views ---

(defn set-view [db view & [id]]
  (-> db
      (assoc :view view)
      (cond-> id (assoc :selected-id id))))

(defn view-new [db]
  (assoc db :view :new :form {:title "" :content "" :tags "" :pages #{} :featured? false}))

;; --- Mobile Navigation ---

(defn toggle-mobile-nav [db]
  (update db :mobile-nav-open? not))

(defn close-mobile-nav [db]
  (assoc db :mobile-nav-open? false))

;; --- Tag Filter / Pages ---

(defn filter-by-tag [db tag]
  (assoc db :view :list :tag-filter tag :author-filter nil :mobile-nav-open? false))

(defn filter-by-author [db author]
  (assoc db :view :list :author-filter author :tag-filter nil))

;; --- History ---

(defn view-history [db]
  (assoc db :view :history))

(defn view-version [db version]
  (assoc db :history-version version :view :history-detail))

;; --- Profile ---

(defn view-profile-start [db]
  (assoc db :view :profile :profile-data nil :admin-users nil))

(defn profile-fetched [db result]
  (-> db
      (assoc :profile-data (get result 'profile))
      (cond-> (get result 'users) (assoc :admin-users (get result 'users)))))

;; --- Toast Notifications ---

(defn add-toast [db type title & [message]]
  (let [id (inc (:toast-counter db))
        toast {:id id :type type :title title :message message}]
    (-> db
        (update :toasts conj toast)
        (assoc :toast-counter id))))

(defn remove-toast [db id]
  (update db :toasts (fn [ts] (filterv #(not= (:id %) id) ts))))
