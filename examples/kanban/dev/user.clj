(ns user
  "REPL development.

   (start!)                ; dev mode: Ann logged in, a demo project seeded
   (start! {:dev {:user {:id \"dev-bob\" :name \"Bob\" :email \"bob@x.test\"}}})
   (sys/stop!)

   GitHub: with the App's config at KANBAN_GITHUB_APP, or else in
   ~/.config/flybot-kanban/github-app.edn, the server runs GitHub connectors,
   for the repos its `:repos` lists.
   (projects)                                  ; [[id name] ...]
   (add-github! project-id \"owner/repo\")      ; mirror a project to a repo
   (connectors)                                ; the connectors in the db
   Webhooks reach http://localhost:8080/hooks/github through the App's smee
   channel: npx smee-client --url <channel> --target http://localhost:8080/hooks/github

   Frontend: (shadow.cljs.devtools.server/start!) (shadow.cljs.devtools.api/watch :app),
   then http://localhost:3000 (proxies to the backend on 8080)."
  (:require
   [clojure.java.io :as io]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.system :as sys]
   [sg.flybot.kanban.server.system.db :as db]))

(def dev-cfg
  {:mode :dev
   :server {:port 8080 :base-url "http://localhost:8080"}
   :db {:backend :mem :id "kanban"}
   :auth {:owner-emails "ann@x.test"}
   :init {:seed? true}
   :dev {:user {:id "dev-ann" :name "Ann" :email "ann@x.test"}}})

(def ^:private github-app-file
  (io/file (System/getProperty "user.home") ".config" "flybot-kanban" "github-app.edn"))

(defn start!
  ([] (start! {}))
  ([config]
   (sys/start! (merge-with merge
                           (cond-> dev-cfg
                             ;; KANBAN_GITHUB_APP, read by `sys/start!`, wins
                             (and (not (System/getenv "KANBAN_GITHUB_APP")) (.exists github-app-file))
                             (assoc :github {:app (str github-app-file)}))
                           config))))

(defn- running [k] (get @@#'sys/system k))

(defn projects []
  (mapv (juxt :project/id :project/name) (db/projects @(:conn (running ::sys/db)))))

(defn connectors []
  (db/connectors @(:conn (running ::sys/db))))

(defn add-github!
  "Mirror project `project-id` to GitHub repo `repo`; `config` as
   `connector.github` describes."
  ([project-id repo] (add-github! project-id repo {}))
  ([project-id repo config]
   (connector/add! (running ::sys/connectors)
                   {:project project-id :system :github :config (assoc config :repo repo)})))

(comment
  (start!)
  (sys/stop!))
