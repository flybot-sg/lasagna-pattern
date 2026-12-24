(ns sg.flybot.kanban.server.system.auth
  "Login as in flybot-site: Google OAuth through oie, identity in the session.

   - GET /oauth2/google starts the flow; Google returns to
     /oauth2/google/callback; oie's login-fn checks the email, upserts the
     user, grants app roles, and keeps the identity in the session.
   - POST /logout clears it.
   - Every request has an identity: a logged-in user's, or `{}`.

   App roles (`:member`, `:admin`, `:owner`) are granted at first login, as
   in flybot-site. What a user sees of the board is decided by project
   memberships instead (see `system.sync`)."
  (:require
   [flybot.oie.core :as oie]
   [flybot.oie.oauth2 :as oie-oauth2]
   [flybot.oie.session :as oie-session]
   [flybot.oie.strategy.session :as oie-session-strategy]
   [sg.flybot.kanban.server.system.db :as db]
   [com.brunobonacci.mulog :as mu]))

(defn- email-allowed? [email pattern]
  (boolean (and pattern email (re-matches pattern email))))

^:rct/test
(comment
  (email-allowed? "a@x.test" nil) ;=> false
  (email-allowed? "a@x.test" #".*@x\.test") ;=> true
  )

(defn initialize-roles!
  "The user's app roles, granted at first login: all three for an owner
   email, else `:member`."
  [conn user-id email owner-emails]
  (let [existing (db/get-user-roles conn user-id)]
    (if (seq existing)
      existing
      (let [roles (if (contains? owner-emails email) #{:member :admin :owner} #{:member})]
        (doseq [r roles] (db/grant-role! conn user-id r))
        (mu/log ::initial-roles-granted :user-id user-id :roles roles)
        roles))))

(defn make-login-fn
  "oie's login-fn: an identity map for an allowed email, else nil (403)."
  [{:keys [allowed-email-pattern owner-emails conn]}]
  (fn [{:keys [sub email name picture]}]
    (if-not (email-allowed? email allowed-email-pattern)
      (do (mu/log ::login-denied :email email) nil)
      (do (db/upsert-user! conn #:user{:id sub :email email :name name :picture (or picture "")})
          {:user-id      sub
           :user-email   email
           :user-name    name
           :user-picture picture
           :roles        (initialize-roles! conn sub email owner-emails)}))))

^:rct/test
(comment
  (def conn (db/create-conn! {:store {:backend :mem :id "auth-rct"} :schema-flexibility :write :keep-history? true}))
  (def login (make-login-fn {:allowed-email-pattern #".*@x\.test" :owner-emails #{"boss@x.test"} :conn conn}))
  (login {:sub "1" :email "a@y.test" :name "A"}) ;=> nil
  (:roles (login {:sub "2" :email "a@x.test" :name "A"})) ;=> #{:member}
  (:roles (login {:sub "3" :email "boss@x.test" :name "B"})) ;=> #{:member :admin :owner}
  (:user/name (db/get-user @conn "2")) ;=> "A"
  (db/release-conn! conn {:store {:backend :mem :id "auth-rct"}})
  )

(defn make-oauth2-profiles
  "oie OAuth2 profiles for Google, or nil without credentials."
  [{:keys [client-id client-secret base-url]} login-fn]
  (when (and client-id client-secret base-url)
    {:google
     {:authorize-uri        "https://accounts.google.com/o/oauth2/v2/auth"
      :access-token-uri     "https://oauth2.googleapis.com/token"
      :client-id            client-id
      :client-secret        client-secret
      :scopes               ["openid" "email" "profile"]
      :launch-uri           "/oauth2/google"
      :redirect-uri         (str base-url "/oauth2/google/callback")
      :landing-uri          "/oauth2/google/success"
      :fetch-profile-fn     (fn [tokens] (oie-oauth2/decode-id-token (:id-token tokens)))
      :login-fn             login-fn
      :success-redirect-uri "/"}}))

(defn wrap-authenticate
  "Session identity, else the anonymous `{}`."
  [handler]
  (oie/wrap-authenticate handler
                         [(oie-session-strategy/session-strategy)
                          {:authenticate (fn [_] {:authenticated {}})}]))

^:rct/test
(comment
  ((wrap-authenticate oie/get-identity) {:session {}}) ;=> {}
  ((wrap-authenticate oie/get-identity) {:session {oie-session/session-key {:user-id "2"}}}) ;=> {:user-id "2"}
  )

(defn wrap-oauth2
  [handler profiles]
  (if profiles
    (oie-oauth2/wrap-oauth2 handler profiles)
    (do (mu/log ::oauth-disabled) handler)))

(defn session-user
  "The user id in a request's session, before `wrap-authenticate`."
  [request]
  (get-in request [:session oie-session/session-key :user-id]))

(defn wrap-logout-route
  "POST /logout clears the session and calls `(on-logout user-id)` for the
   user it held; oie's handler answers other methods with 405."
  ([handler] (wrap-logout-route handler (fn [_])))
  ([handler on-logout]
   (let [logout (oie-session/logout-handler {:redirect-uri "/"})]
     (fn [request]
       (if (= "/logout" (:uri request))
         (do (when-let [uid (and (= :post (:request-method request)) (session-user request))]
               (on-logout uid))
             (logout request))
         (handler request))))))

^:rct/test
(comment
  ;; logout: POST only, and the user is told about
  (def out (atom []))
  (def app (wrap-logout-route (fn [_] {:status 200}) #(swap! out conj %)))
  (:status (app {:uri "/logout" :request-method :get :session {oie-session/session-key {:user-id "2"}}})) ;=> 405
  (:status (app {:uri "/logout" :request-method :post :session {oie-session/session-key {:user-id "2"}}})) ;=> 302
  @out ;=> ["2"]
  )

(defn wrap-dev-user
  "Log `dev-user` in on every request (dev mode)."
  [handler dev-user]
  (if-not dev-user
    handler
    (fn [request]
      (handler (assoc-in request [:session oie-session/session-key]
                         {:user-id      (:id dev-user)
                          :user-email   (:email dev-user)
                          :user-name    (:name dev-user)
                          :roles        (:roles dev-user)})))))
