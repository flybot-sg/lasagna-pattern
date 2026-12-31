(ns sg.flybot.flybot-site.ui.core.pull
  "Pull spec definitions — pattern + :then as data.

   Each named operation resolves to {:pattern ... :then ...}.
   :pattern is a pull pattern sent to the API.
   :then is either (fn [response] effect-map) or a static effect-map.

   Pure data functions — no JS dependencies, testable on the JVM."
  (:require [sg.flybot.flybot-site.ui.core.db :as db]
            [sg.flybot.flybot-site.ui.core.log :as log]))

;;=============================================================================
;; Static Specs
;;=============================================================================

(def ^:private init-spec
  "Fetch posts and current user in a single pull request.
   Always includes :member — server skips error branches for guests (partial success)."
  {:pattern '{:guest {:posts ?posts} :member {:me ?user}}
   :then    (fn [r] {:db #(db/init-fetched % r)})})

(def ^:private refresh-users-spec
  "Re-fetch users list (owner only)."
  {:pattern '{:owner {:users ?users}}
   :then    (fn [r] {:db #(assoc % :admin-users (get r 'users))})})

;;=============================================================================
;; Resolve
;;=============================================================================
(defn resolve-pull
  "Resolve a named pull operation to {:pattern ... :then ...}.
   Returns nil if no fetch needed (e.g., guest with cached post).
   Mutation specs use the response directly — no re-fetch."
  {:examples {;; --- select-post ---
              ;; cached + guest → nil (no fetch needed)
              [:select-post {:selected-id 1 :posts [{:post/id 1}] :user nil}]
                nil
              ;; --- unknown operation ---
              [:nonexistent {}] nil}}
  [op db]
  (let [[op-key & args] (if (vector? op) op [op])]
    (case op-key
      :init init-spec
      :select-post
        (let [id (:selected-id db)
              cached? (some #(= (:post/id %) id) (:posts db))
              logged-in? (db/logged-in? db)]
          (cond (and cached? (not logged-in?)) nil
                cached? {:pattern {:member {:posts/history {{:post/id id}
                                                              '?versions}}}
                         :then (fn [r]
                                 {:db #(assoc %
                                         :history (or (get r 'versions) []))})}
                :else {:pattern (cond-> {:guest {:posts {{:post/id id} '?post}}}
                                  logged-in? (assoc :member
                                               {:posts/history {{:post/id id}
                                                                  '?versions}}))
                       :then (fn [r] {:db #(db/post-detail-fetched % r)})}))
      :create-post {:pattern {(if (db/admin-or-owner? db) :admin :member)
                                {:posts {[nil (db/form->post-data db)] '?post}}}
                    :then (fn [r]
                            {:db #(db/post-created % (get r 'post))
                             :history :push
                             :toast {:type :success :title "Post saved"}})}
      :update-post (let [id (:selected-id db)
                         role-key (if (db/admin-or-owner? db) :admin :member)]
                     {:pattern {role-key {:posts {[{:post/id id}
                                                   (db/form->post-data db)]
                                                    '?post}}}
                      :then (fn [r]
                              {:db #(db/post-updated % (get r 'post))
                               :history :push
                               :toast {:type :success :title "Post saved"}})})
      :delete-post (let [id (first args)
                         role-key (if (db/admin-or-owner? db) :admin :member)]
                     {:pattern {role-key {:posts {[{:post/id id} nil] '?_}}}
                      :then (fn [_]
                              {:db #(db/post-deleted % id)
                               :history :push
                               :toast {:type :success :title "Post deleted"}})})
      :restore-version
        (let [version (first args)
              id (:post/id version)
              role-key (if (db/admin-or-owner? db) :admin :member)]
          {:pattern {role-key {:posts {[{:post/id id}
                                        {:post/title (:post/title version)
                                         :post/content (:post/content version)}]
                                         '?post}}}
           :then (fn [r]
                   {:db #(db/post-updated % (get r 'post))
                    :history :push
                    :toast {:type :success :title "Post saved"}})})
      :fetch-profile {:pattern (cond-> '{:member {:me/profile ?profile}}
                                 (db/admin-or-owner? db) (assoc :owner
                                                           '{:users ?users}))
                      :then (fn [r] {:db #(db/profile-fetched % r)})}
      :grant-admin (let [user-id (first args)]
                     {:pattern {:owner {:users/roles {[nil
                                                       {:user/id user-id
                                                        :role/name :admin}]
                                                        '?_}}}
                      :then {:db #(assoc % :loading? false)
                             :pull refresh-users-spec
                             :toast {:type :success :title "Role updated"}}})
      :revoke-admin (let [user-id (first args)]
                      {:pattern {:owner {:users/roles {[{:user/id user-id
                                                         :role/name :admin} nil]
                                                         '?_}}}
                       :then {:db #(assoc % :loading? false)
                              :pull refresh-users-spec
                              :toast {:type :success :title "Role updated"}}})
      :refresh-users refresh-users-spec
      (do (log/warn "Unknown pull operation:" op-key) nil))))
