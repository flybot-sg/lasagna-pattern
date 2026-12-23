(ns sg.flybot.kanban.server.system.cfg
  "Configuration: Malli schema, defaults and environment, as flybot-site.

   Modes:
   - `:prod` (default): needs Google OAuth and a session secret
   - `:dev-with-oauth2`: needs Google OAuth
   - `:dev`: logs in a configured user on every request, no OAuth

   ```clojure
   {:mode :dev
    :server {:port 8080 :base-url \"http://localhost:8080\"}
    :db {:backend :mem :id \"kanban\"}          ; or {:backend :file :path \"...\"}
    :auth {:google-client-id \"...\" :google-client-secret \"...\"
           :owner-emails \"a@x.test\" :allowed-email-pattern \".*@x\\\\.test$\"}
    :session {:secret \"32 hex chars\" :timeout 43200}
    :init {:seed? true}
    :dev {:user {:id \"dev-ann\" :name \"Ann\" :email \"ann@x.test\"}}}
   ```"
  (:require
   [clojure.string :as str]
   [malli.core :as m]))

(def ^:private oauth
  [:map
   [:google-client-id :string]
   [:google-client-secret :string]
   [:owner-emails {:optional true} [:maybe [:or :string [:set :string]]]]
   [:allowed-email-pattern {:optional true} [:maybe :string]]])

(def ^:private common
  [[:server {:optional true} [:map
                              [:port {:optional true} :int]
                              [:base-url {:optional true} :string]]]
   [:db {:optional true} [:multi {:dispatch :backend}
                          [:mem [:map [:backend [:= :mem]] [:id {:optional true} :string]]]
                          [:file [:map [:backend [:= :file]] [:path :string]]]]]
   [:init {:optional true} [:map [:seed? {:optional true} [:maybe :boolean]]]]
   [:log {:optional true} [:map
                           [:publishers {:optional true} [:vector [:map [:type :keyword]]]]
                           [:context {:optional true} :map]]]
   [:dev {:optional true} [:map [:user {:optional true} [:maybe [:map
                                                                 [:id :string]
                                                                 [:name :string]
                                                                 [:email :string]
                                                                 [:roles {:optional true} [:set :keyword]]]]]]]])

(def config-schema
  (m/schema
   [:multi {:dispatch :mode}
    [:prod (into [:map [:mode [:= :prod]]
                  [:auth oauth]
                  [:session [:map [:secret :string] [:timeout {:optional true} [:maybe :int]]]]]
                 common)]
    [:dev-with-oauth2 (into [:map [:mode [:= :dev-with-oauth2]]
                             [:auth oauth]
                             [:session {:optional true} :map]]
                            common)]
    [:dev (into [:map [:mode [:= :dev]]
                 [:auth {:optional true} :map]
                 [:session {:optional true} :map]]
                common)]]))

(def defaults
  {:mode :prod
   :server {:port 8080 :base-url "http://localhost:8080"}
   :db {:backend :mem :id "kanban"}
   :auth {:owner-emails #{}}
   :session {:timeout 43200}
   :init {:seed? false}
   :log {:publishers [{:type :console}]
         :context {:app "kanban"}}})

(defn apply-defaults
  "Deep merge of `cfg` over the defaults; nil values keep the default."
  [cfg]
  (letfn [(deep-merge [a b]
            (if (and (map? a) (map? b))
              (merge-with deep-merge a b)
              (if (some? b) b a)))]
    (deep-merge defaults cfg)))

(defn parse-set
  "A comma-separated string, or a set, as a set."
  [s]
  (cond
    (set? s) s
    (str/blank? s) #{}
    :else (set (map str/trim (str/split s #",")))))

(defn parse-email-pattern [s]
  (when-not (str/blank? s) (re-pattern s)))

(defn parse-session-secret
  "32 hex characters as 16 bytes."
  [s]
  (when-not (str/blank? s)
    (let [hex (str/replace s #"[^0-9a-fA-F]" "")]
      (when-not (= 32 (count hex))
        (throw (ex-info "Session secret must be 32 hex characters (16 bytes)" {:length (count hex)})))
      (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16)) (partition 2 hex))))))

^:rct/test
(comment
  (count (parse-session-secret "0123456789abcdef0123456789abcdef")) ;=> 16
  )

(defn prepare-cfg
  "Defaults applied, sets parsed, validated. Throws when invalid."
  [cfg]
  (let [cfg (-> (apply-defaults cfg)
                (update-in [:auth :owner-emails] parse-set))]
    (when-not (m/validate config-schema cfg)
      (throw (ex-info "Invalid config" {:errors (m/explain config-schema cfg)})))
    cfg))

^:rct/test
(comment
  (:mode (prepare-cfg {:mode :dev})) ;=> :dev
  (prepare-cfg {:mode :prod}) ;throws=>> {:error/message "Invalid config"}
  (:mode (prepare-cfg {:mode :prod
                       :auth {:google-client-id "id" :google-client-secret "s"}
                       :session {:secret "0123456789abcdef0123456789abcdef"}})) ;=> :prod
  (prepare-cfg {:mode :dev :db {:backend :file}}) ;throws=>> {:error/message "Invalid config"}
  (get-in (prepare-cfg {:mode :dev :auth {:owner-emails "a@x.test, b@x.test"}}) [:auth :owner-emails])
  ;=> #{"a@x.test" "b@x.test"}
  )

(defn- env [k] (System/getenv k))

(defn config-from-env
  "Config from environment variables: KANBAN_MODE, KANBAN_PORT,
   KANBAN_BASE_URL, DATAHIKE_BACKEND, DATAHIKE_PATH, DATAHIKE_ID,
   GOOGLE_CLIENT_ID, GOOGLE_CLIENT_SECRET, KANBAN_OWNER_EMAILS,
   KANBAN_ALLOWED_EMAILS, SESSION_SECRET, SESSION_TIMEOUT, KANBAN_SEED,
   KANBAN_GITHUB_APP (the path to the GitHub App's EDN config, see
   `connector.github/read-app-config`)."
  []
  (cond-> {:server {:port (some-> (env "KANBAN_PORT") parse-long)
                    :base-url (env "KANBAN_BASE_URL")}
           :db (cond-> {:backend (some-> (env "DATAHIKE_BACKEND") keyword)}
                 (env "DATAHIKE_PATH") (assoc :path (env "DATAHIKE_PATH"))
                 (env "DATAHIKE_ID") (assoc :id (env "DATAHIKE_ID")))
           :auth {:google-client-id (env "GOOGLE_CLIENT_ID")
                  :google-client-secret (env "GOOGLE_CLIENT_SECRET")
                  :owner-emails (env "KANBAN_OWNER_EMAILS")
                  :allowed-email-pattern (env "KANBAN_ALLOWED_EMAILS")}
           :session {:secret (env "SESSION_SECRET")
                     :timeout (some-> (env "SESSION_TIMEOUT") parse-long)}
           :init {:seed? (= "true" (env "KANBAN_SEED"))}
           :github {:app (env "KANBAN_GITHUB_APP")}}
    (env "KANBAN_MODE") (assoc :mode (keyword (env "KANBAN_MODE")))))
