(ns sg.flybot.kanban.server.system
  "The system, a fun-map `life-cycle-map` as in flybot-site.

   ```clojure
   (def sys (make-system {:mode :dev}))
   (::http-server sys)   ; starts everything it needs
   (halt! sys)
   ```

   Jetty serves:
   - `/sync`: the board, over Server-Sent Events (`remote.sync.sse`)
   - `/api`: the pull API (`remote`)
   - `/oauth2/google`, `/logout`: login, as flybot-site
   - everything else: the single-page app

   Modes, as flybot-site: `:prod`, `:dev` (a configured user is logged in on
   every request), `:dev-with-oauth2`."
  (:gen-class)
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [com.brunobonacci.mulog :as mu]
   [datahike.api :as d]
   [ring.adapter.jetty :as jetty]
   [ring.middleware.content-type :refer [wrap-content-type]]
   [ring.middleware.keyword-params :refer [wrap-keyword-params]]
   [ring.middleware.not-modified :refer [wrap-not-modified]]
   [ring.middleware.params :refer [wrap-params]]
   [ring.middleware.resource :refer [wrap-resource]]
   [ring.middleware.session :refer [wrap-session]]
   [ring.middleware.session.cookie :refer [cookie-store]]
   [ring.middleware.session-timeout :refer [wrap-idle-session-timeout]]
   [robertluo.fun-map :refer [fnk life-cycle-map closeable halt!]]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.connector.github :as github]
   [sg.flybot.kanban.server.system.api :as api]
   [sg.flybot.kanban.server.system.auth :as auth]
   [sg.flybot.kanban.server.system.cfg :as cfg]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.lasagna.remote :as remote]
   [sg.flybot.lasagna.remote.sync.sse :as sse]
   [sg.flybot.lasagna.sync.server :as server])
  (:import
   [java.util.concurrent Executors TimeUnit]))

;;=============================================================================
;; Middleware
;;=============================================================================

(def ^:private csp-sources
  {"default-src" ["'self'"]
   "script-src" ["'self'"]
   "style-src" ["'self'" "'unsafe-inline'" "https://fonts.googleapis.com"]
   "font-src" ["'self'" "https://fonts.gstatic.com"]
   "img-src" ["'self'" "data:" "https:"]
   "connect-src" ["'self'"]
   "frame-ancestors" ["'none'"]
   "form-action" ["'self'"]
   "base-uri" ["'self'"]
   "object-src" ["'none'"]})

(defn- csp [sources]
  (str/join "; " (for [[k vs] (sort sources)] (str/join " " (cons k vs)))))

(def ^:private prod-security-headers
  {"Content-Security-Policy" (csp csp-sources)
   "X-Frame-Options" "DENY"
   "X-Content-Type-Options" "nosniff"
   "Referrer-Policy" "strict-origin-when-cross-origin"
   "Strict-Transport-Security" "max-age=31536000; includeSubDomains"})

(def ^:private dev-security-headers
  "A CSP that admits shadow-cljs's eval and websocket."
  (assoc prod-security-headers
         "Content-Security-Policy" (csp (-> csp-sources
                                            (update "script-src" conj "'unsafe-eval'")
                                            (update "connect-src" conj "ws://localhost:*")))))

(defn- wrap-security-headers [handler headers]
  (fn [request] (some-> (handler request) (update :headers merge headers))))

(defn- wrap-error-handler [handler]
  (fn [request]
    (try (handler request)
         (catch Exception e
           (mu/log ::unhandled-exception :error (ex-message e) :uri (:uri request))
           {:status 500 :headers {"Content-Type" "text/plain"} :body "Internal server error"}))))

(defn- ex->error
  "The wire error of `remote` for an exception of the API, which is logged unless
   it is a refusal."
  [e _]
  (let [error (remote/default-ex->error e)]
    (when (= :execution-error (:code error))
      (mu/log ::api-exception :exception e))
    error))

(defn- index-html []
  (let [js (or (some-> (io/resource "public/js/manifest.edn") slurp read-string
                       (->> (filter #(= :main (:module-id %))) first :output-name))
               "main.js")]
    (-> (io/resource "index-template.html") slurp
        (str/replace "{{main-js}}" (str "/js/" js)))))

(defn- generate-session-key []
  (let [bs (byte-array 16)] (.nextBytes (java.security.SecureRandom.) bs) bs))

(defn- session-config [session-key secure?]
  {:store (cookie-store {:key (or session-key (generate-session-key))})
   :cookie-attrs {:same-site :lax :http-only true :secure secure?}})

;;=============================================================================
;; Seed
;;=============================================================================

(def ^:private demo-cards
  "Title, then `[days-ago lane]` moves, the first creating the card."
  [["Write the design doc"          [20 :todo] [19 :doing] [16 :done]]
   ["Board over sync"               [20 :backlog] [15 :todo] [12 :doing] [8 :review] [6 :done]]
   ["Pull API for projects"         [19 :todo] [14 :doing] [11 :done]]
   ["Offline edits"                 [18 :backlog] [10 :todo] [6 :doing] [3 :review]]
   ["Drag and drop between lanes"   [17 :backlog] [9 :doing] [4 :done]]
   ["GitHub connector"              [15 :backlog]]
   ["Connector framework"           [15 :backlog] [3 :todo]]
   ["Card history"                  [12 :backlog] [5 :todo] [2 :doing]]
   ["Cumulative flow chart"         [12 :backlog] [4 :todo] [1 :doing]]
   ["Lane editing UI"               [8 :backlog]]
   ["Rename projects"               [7 :backlog] [2 :todo]]
   ["Fix rank ties"                 [6 :todo] [5 :doing] [4 :review] [3 :done]]])

(defn seed!
  "A demo project of `user-id`'s, unless they have one: cards that moved
   through its lanes over the last three weeks, so its progress shows."
  [conn user-id]
  (when (empty? (db/memberships @conn user-id))
    (let [pid   (:project/id (db/create-project! conn user-id {:project/name "Demo"}))
          now   (System/currentTimeMillis)
          day   (* 24 60 60 1000)
          moves (sort-by first
                         (for [[i [title & steps]] (map-indexed vector demo-cards)
                               [j [ago lane]]      (map-indexed vector steps)]
                           [(- now (* ago day) (* (- 600 (* 7 i)) 60 1000)) i j title lane]))
          ids   (vec (repeatedly (count demo-cards) #(str (random-uuid))))]
      (doseq [[t i j title lane] moves]
        (let [id     (nth ids i)
              before (when (pos? j) (db/card @conn id))
              after  (if before
                       (assoc before :card/lane lane)
                       {:card/id id :card/project pid :card/title title :card/lane lane
                        :card/rank (str (nth "ABCDEFGHIJKLMNOPQRSTUVWXYZ" i))})]
          (d/transact conn (conj (db/card-tx user-id before after [:card/lane])
                                 {:db/id :db/current-tx :db/txInstant (java.util.Date. (long t))}))))
      (mu/log ::seeded :project pid))))

;;=============================================================================
;; System
;;=============================================================================

(defn make-base-system
  "The production system. `make-dev-system` replaces components of it."
  [config]
  (let [{:keys [server db auth session log init] gh :github} (cfg/prepare-cfg config)
        {:keys [port base-url]} server
        db-cfg {:store (cond-> {:backend (:backend db)}
                         (:id db) (assoc :id (:id db))
                         (:path db) (assoc :path (:path db)))
                :schema-flexibility :write
                :keep-history? true}]
    (life-cycle-map
     {::port port
      ::seed? (:seed? init)
      ::security-headers prod-security-headers
      ::session-key (cfg/parse-session-secret (:secret session))
      ::secure-cookies? true
      ::dev-user nil

      ::logger
      (fnk []
           (let [stop (mu/start-publisher! {:type :multi :publishers (:publishers log)})]
             (when-let [ctx (:context log)] (mu/set-global-context! ctx))
             (closeable {} #(do (Thread/sleep 100) (stop)))))

      ::db
      (fnk [::logger]
           (let [conn (db/create-conn! db-cfg)]
             (mu/log ::db-connected :backend (get-in db-cfg [:store :backend]))
             (closeable {:conn conn} #(db/release-conn! conn db-cfg))))

      ::sync
      (fnk [::db]
           (let [srv    (ksync/start (:conn db))
                 timer  (Executors/newSingleThreadScheduledExecutor)
                 reader (Executors/newSingleThreadScheduledExecutor)]
             ;; forget subscriptions detached for over 10 minutes
             (.scheduleAtFixedRate timer #(try (server/expire! srv 600000)
                                               (catch Exception e (mu/log ::expire-failed :error (ex-message e))))
                                   1 1 TimeUnit/MINUTES)
             ;; read the source again where it could not be read, e.g. the
             ;; database failed, so that clients catch up without waiting
             ;; for the next change (nothing to do otherwise). Its own
             ;; thread, so that a hung database read does not hold up
             ;; expiry; Throwable, as anything escaping would cancel it
             (.scheduleWithFixedDelay reader #(try (ksync/read-unread! srv)
                                                   (catch Throwable e (mu/log ::read-unread-failed :error (ex-message e))))
                                      30 30 TimeUnit/SECONDS)
             (closeable {:server srv} #(do (.shutdownNow timer) (.shutdownNow reader)))))

      ;; the GitHub App connectors run on, when configured (KANBAN_GITHUB_APP)
      ::github-app
      (fnk []
           (when-let [path (:app gh)]
             (let [app (github/app (github/read-app-config path))]
               (mu/log ::github-app :app-id (:app-id app) :webhooks? (some? (:webhook-secret app)))
               (closeable app #(github/shutdown! app)))))

      ;; the kinds of connector the server can run: `{system (fn [connector]
      ;; impl)}` (see `server.connector`)
      ::connector-factories
      (fnk [::db ::github-app]
           (cond-> {}
             github-app (assoc :github (github/factory github-app (:conn db)))))

      ::connectors
      (fnk [::db ::sync ::connector-factories]
           (let [reg (connector/start-all! (connector/registry {:conn      (:conn db)
                                                                :hub       (:server sync)
                                                                :factories connector-factories}))]
             (closeable reg #(connector/stop-all! reg))))

      ::api-fn
      (fnk [::db ::sync ::connectors]
           (api/make-api {:conn (:conn db) :sync (:server sync) :connectors connectors}))

      ::ring-app
      (fnk [::db ::sync ::api-fn ::dev-user ::session-key ::secure-cookies? ::security-headers
            ::github-app ::connectors]
           (let [conn     (:conn db)
                 html     (index-html)
                 profiles (auth/make-oauth2-profiles
                           {:client-id (:google-client-id auth)
                            :client-secret (:google-client-secret auth)
                            :base-url base-url}
                           (auth/make-login-fn {:allowed-email-pattern (cfg/parse-email-pattern (:allowed-email-pattern auth))
                                                :owner-emails (:owner-emails auth)
                                                :conn conn}))]
             (-> (fn [_] {:status 200
                          :headers {"Content-Type" "text/html" "Cache-Control" "no-store"}
                          :body html})
                 (wrap-resource "public")
                 wrap-content-type
                 wrap-not-modified
                 (remote/wrap-api api-fn {:path "/api" :ex->error ex->error})
                 (sse/wrap-sync (:server sync) {:path "/sync" :client-id ksync/client-id})
                 auth/wrap-authenticate
                 ;; a session that ends closes its sync connections
                 (auth/wrap-logout-route #(ksync/disconnect-user! (:server sync) %))
                 (auth/wrap-oauth2 profiles)
                 (auth/wrap-dev-user dev-user)
                 (wrap-idle-session-timeout {:timeout (:timeout session)
                                             :timeout-handler (fn [request]
                                                                (some->> (auth/session-user request)
                                                                         (ksync/disconnect-user! (:server sync)))
                                                                {:status 302 :headers {"Location" "/"} :body ""})})
                 (wrap-session (session-config session-key secure-cookies?))
                 wrap-keyword-params
                 wrap-params
                 ;; GitHub's deliveries: no session, signed instead
                 (cond-> github-app
                   (github/wrap-webhook {:path    "/hooks/github"
                                         :secret  (:webhook-secret github-app)
                                         :deliver #(github/deliver! connectors %)}))
                 wrap-error-handler
                 (wrap-security-headers security-headers))))

      ::http-server
      (fnk [::ring-app ::port ::connectors]
           (let [jetty (jetty/run-jetty ring-app {:port port :join? false})
                 port  (.getPort (.getURI jetty))]
             (mu/log ::server-started :port port)
             (closeable {:port port} #(.stop jetty))))})))

(defn- dev-user-component
  "Logs in the configured user; grants their roles, seeds their demo project."
  [{:keys [id name email roles]}]
  (fnk [::db ::seed?]
       (let [conn  (:conn db)
             roles (or roles #{:member :admin :owner})]
         (db/upsert-user! conn #:user{:id id :email email :name name :picture ""})
         (doseq [r roles] (db/grant-role! conn id r))
         (when seed? (seed! conn id))
         {:id id :name name :email email :roles roles})))

(defn make-dev-system
  "Dev: a configured user is logged in on every request, insecure cookies,
   a CSP that admits shadow-cljs."
  [config]
  (let [{:keys [dev]} (cfg/prepare-cfg config)]
    (cond-> (assoc (make-base-system config)
                   ::secure-cookies? false
                   ::security-headers dev-security-headers)
      (:user dev) (assoc ::dev-user (dev-user-component (:user dev))))))

(defn make-dev-oauth-system
  "Dev with the real OAuth flow."
  [config]
  (assoc (make-base-system config)
         ::secure-cookies? false
         ::security-headers dev-security-headers))

(defn make-system
  ([] (make-system {}))
  ([config]
   (case (:mode (cfg/prepare-cfg config))
     :dev (make-dev-system config)
     :dev-with-oauth2 (make-dev-oauth-system config)
     (make-base-system config))))

;;=============================================================================
;; REPL
;;=============================================================================

(defonce ^:private system (atom nil))

(defn start!
  ([] (start! {}))
  ([config]
   (when @system (halt! @system))
   (let [sys (make-system (merge (cfg/config-from-env) config))]
     (::http-server sys)
     (reset! system sys))))

(defn stop! []
  (when @system
    (halt! @system)
    (reset! system nil)))

(defn -main [& _]
  (start!)
  @(promise))
