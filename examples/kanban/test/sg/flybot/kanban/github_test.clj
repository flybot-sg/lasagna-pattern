(ns sg.flybot.kanban.github-test
  "The GitHub connector: the App's key and JWT, webhook signatures, and a
   project mirrored to a fake GitHub API, in process."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [flybot.oie.core :as oie]
   [jsonista.core :as json]
   [ring.mock.request :as mock]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.connector.github :as github]
   [sg.flybot.kanban.server.connector.local :as local]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww])
  (:import
   [java.nio.charset StandardCharsets]
   [java.security KeyPairGenerator Signature]
   [java.time Instant]
   [java.util Base64 HexFormat]
   [javax.crypto Mac]
   [javax.crypto.spec SecretKeySpec]))

;;=============================================================================
;; The App's key and JWT
;;=============================================================================

(defn- pem [label ^bytes der]
  (str "-----BEGIN " label "-----\n"
       (str/join "\n" (map #(apply str %) (partition-all 64 (.encodeToString (Base64/getEncoder) der))))
       "\n-----END " label "-----\n"))

(def ^:private key-pair
  (delay (.generateKeyPair (doto (KeyPairGenerator/getInstance "RSA") (.initialize 2048)))))

(defn- b64url-decode [^String s] (.decode (Base64/getUrlDecoder) s))

(deftest private-key-test
  (let [k     (.getPrivate ^java.security.KeyPair @key-pair)
        pkcs8 (.getEncoded k)
        ;; a 2048-bit key's PKCS#8 wraps its PKCS#1 form after 26 bytes
        pkcs1 (java.util.Arrays/copyOfRange pkcs8 26 (alength pkcs8))]
    (testing "PKCS#8 and PKCS#1 (as GitHub gives it) read to the same key"
      (is (= k (github/private-key (pem "PRIVATE KEY" pkcs8))))
      (is (= k (github/private-key (pem "RSA PRIVATE KEY" pkcs1)))))))

(deftest app-jwt-test
  (let [kp  ^java.security.KeyPair @key-pair
        jwt (github/app-jwt 42 (.getPrivate kp) 1000000)
        [h p s] (str/split jwt #"\.")]
    (is (= {:alg "RS256" :typ "JWT"} (json/read-value (b64url-decode h) json/keyword-keys-object-mapper)))
    (is (= {:iat 999940 :exp 1000540 :iss "42"} (json/read-value (b64url-decode p) json/keyword-keys-object-mapper)))
    (is (.verify (doto (Signature/getInstance "SHA256withRSA")
                   (.initVerify (.getPublic kp))
                   (.update (.getBytes (str h "." p) StandardCharsets/UTF_8)))
                 (b64url-decode s)))))

;;=============================================================================
;; Webhooks
;;=============================================================================

(defn- sign [secret ^String body]
  (let [mac (doto (Mac/getInstance "HmacSHA256")
              (.init (SecretKeySpec. (.getBytes ^String secret StandardCharsets/UTF_8) "HmacSHA256")))]
    (str "sha256=" (.formatHex (HexFormat/of) (.doFinal mac (.getBytes body StandardCharsets/UTF_8))))))

(defn- delivery [event body & [signature]]
  (-> (mock/request :post "/hooks/github" body)
      (mock/header "X-GitHub-Event" event)
      (mock/header "X-Hub-Signature-256" (or signature (sign "s3cret" body)))
      (mock/content-type "application/json")))

(deftest webhook-test
  (let [got     (atom [])
        handler (github/wrap-webhook (fn [_] {:status 404}) {:path "/hooks/github" :secret "s3cret"
                                                             :deliver #(swap! got conj %)})
        body    (json/write-value-as-string {:action "edited" :repository {:full_name "o/r"} :issue {:number 1}})]
    (testing "a signed delivery is parsed and handed on"
      (is (= 202 (:status (handler (delivery "issues" body)))))
      (is (= [{:event "issues" :payload {:action "edited" :repository {:full_name "o/r"} :issue {:number 1}}}] @got)))
    (testing "a delivery not signed with the secret is refused"
      (is (= 401 (:status (handler (delivery "issues" body (sign "other" body))))))
      (is (= 401 (:status (handler (delivery "issues" (str body " ") (sign "s3cret" body))))))
      (is (= 1 (count @got))))
    (testing "a form-encoded delivery, the App's other content type, is read too"
      (let [form (str "payload=" (java.net.URLEncoder/encode body "UTF-8"))]
        (is (= 202 (:status (handler (-> (delivery "issues" form) (mock/content-type "application/x-www-form-urlencoded"))))))
        (is (= (first @got) (second @got)))))
    (testing "ping is answered"
      (is (= 200 (:status (handler (delivery "ping" "{}"))))))
    (testing "other paths go on"
      (is (= 404 (:status (handler (mock/request :get "/hooks/github"))))))
    (testing "without a secret, nothing is taken"
      (let [h (github/wrap-webhook (fn [_] nil) {:path "/hooks/github" :secret nil :deliver #(swap! got conj %)})]
        (is (= 503 (:status (h (delivery "issues" body)))))))))

;;=============================================================================
;; A fake GitHub API
;;=============================================================================

(def ^:private t0 (.toEpochMilli (Instant/parse "2026-12-06T00:00:00Z")))

(defn- gh-time [s] (str (Instant/ofEpochMilli (+ t0 (* 1000 s)))))

(defn- fake-github
  "A GitHub API over atom `gh`: `{:clock s :issues {n issue} :labels #{name}
   :calls [[method path]]}`. Returns an `:http` fn."
  [gh]
  (fn [{:keys [method url headers body]}]
    (let [u      (java.net.URI. url)
          path   (.getPath u)
          query  (into {} (for [kv (some-> (.getRawQuery u) (str/split #"&"))]
                            (let [[k v] (str/split kv #"=" 2)] [k (java.net.URLDecoder/decode (str v) "UTF-8")])))
          body   (some-> body (json/read-value json/keyword-keys-object-mapper))
          ok     (fn [status x & [hdrs]] {:status status :headers (or hdrs {}) :body (json/write-value-as-string x)})
          tick!  #(:clock (swap! gh update :clock inc))]
      (swap! gh update :calls (fnil conj []) [method path])
      (cond
        (and (= :post method) (re-matches #"/app/installations/77/access_tokens" path))
        (ok 201 {:token "tok" :expires_at (str (.plusSeconds (Instant/now) 3600))})

        (= [:get "/repos/o/r/installation"] [method path])
        (ok 200 {:id 77})

        (not= "Bearer tok" (get headers "Authorization"))
        (ok 401 {:message "Bad credentials"})

        (= [:get "/repos/o/r/labels"] [method path])
        (ok 200 (mapv (fn [n] {:name n}) (sort (:labels @gh))))

        (= [:post "/repos/o/r/labels"] [method path])
        (do (swap! gh update :labels conj (:name body)) (ok 201 body))

        (= [:get "/repos/o/r/issues"] [method path])
        (let [since  (some-> (get query "since") Instant/parse .toEpochMilli)
              issues (->> (vals (:issues @gh))
                          (filter #(or (nil? since) (>= (.toEpochMilli (Instant/parse (:updated_at %))) since)))
                          (sort-by :updated_at) vec)
              etag   (str "\"" (hash issues) "\"")]
          (if (= etag (get headers "If-None-Match"))
            (do (swap! gh update :not-modified (fnil inc 0))
                {:status 304 :headers {} :body ""})
            (ok 200 issues {"etag" etag})))

        (and (= :patch method) (re-matches #"/repos/o/r/issues/\d+" path))
        (let [n (parse-long (last (str/split path #"/")))
              s (tick!)]
          (swap! gh update-in [:issues n]
                 #(cond-> (assoc % :title (:title body) :body (:body body) :updated_at (gh-time s)
                                 :labels (mapv (fn [l] {:name l}) (:labels body)))
                    (:state body) (assoc :state (:state body))))
          (ok 200 (get-in @gh [:issues n])))

        :else (ok 404 {:message (str "no route " method " " path)})))))

(defn- issue [n title labels & {:as more}]
  (merge {:number n :title title :body nil :state "open" :updated_at (gh-time n)
          :labels (mapv (fn [l] {:name l}) labels)}
         more))

(defn- edit-on-github!
  "Change issue `n` with `f`, as someone on GitHub would; the webhook
   delivery GitHub would send. `same-second?`: GitHub's clock has not
   ticked since the last change."
  [gh n f & {:keys [action same-second?] :or {action "edited"}}]
  (let [s (:clock (if same-second? @gh (swap! gh update :clock inc)))
        i (get-in (swap! gh update-in [:issues n] #(assoc (f %) :updated_at (gh-time s))) [:issues n])]
    {:event "issues" :payload {:action action :issue i :repository {:full_name "o/r"}}}))

;;=============================================================================
;; A project mirrored to it
;;=============================================================================

(def ^:private db-cfg {:store {:backend :mem :id "github-test"} :schema-flexibility :write :keep-history? true})

(defn- eventually [f]
  (loop [i 0]
    (or (f) (when (< i 300) (Thread/sleep 10) (recur (inc i))))))

(defn- user-client [srv user-id]
  (let [c (remote-sync/connect (local/transport srv {::oie/identity {:user-id user-id}})
                               {:client-id (str "user:" user-id "/test")
                                :replica   (lww/replica (assoc board/layout :actor user-id))})
        ready (promise)]
    (conn/subscribe! c :board '{:projects ?projects :cards ?cards} {:mode :replica :scope [:member]}
                     (fn [_]) #(deliver ready %))
    (deref ready 5000 nil)
    c))

(defn- change! [c f]
  (let [p (promise)]
    (conn/change! c :board f #(deliver p %))
    (deref p 5000 {:error :timeout})))

(defn- calls [gh method path] (count (filter #{[method path]} (:calls @gh))))

(deftest github-connector-test
  (let [gh   (atom {:clock 10
                    :labels #{"bug"}
                    :issues {1 (issue 1 "Tracked" ["kanban" "bug" "lane:doing"])
                             2 (issue 2 "Not on the board" ["bug"] :state "closed")
                             3 (issue 3 "A pull request" ["kanban"] :pull_request {:url "..."})
                             4 (issue 4 "Done already" ["kanban"] :state "closed")
                             5 (issue 5 "Open, unlabelled" ["bug"] :author_association "COLLABORATOR")
                             6 (issue 6 "Closed, a lane label only" ["lane:todo"] :state "closed")
                             7 (issue 7 "Opened by a stranger" [] :author_association "NONE")}})
        app  (github/app {:app-id 1 :key (.getPrivate ^java.security.KeyPair @key-pair) :http (fake-github gh) :repos #{"o/*"}})
        dbc  (db/create-conn! db-cfg)
        srv  (ksync/start dbc)
        reg  (connector/registry {:conn dbc :hub srv :reconcile-ms 600000
                                  :factories {:github (github/factory app dbc)}})]
    (try
      (db/upsert-user! dbc {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid  (:project/id (db/create-project! dbc "ann" {:project/name "P"}))
            cid  (:connector/id (connector/add! reg {:project pid :system :github :config {:repo "o/r"}}))
            e    (connector/running reg cid)
            card #(some->> (db/link @dbc cid %) :link/card (db/card @dbc))
            ann  (user-client srv "ann")]

        (testing "the lane labels and the import label are created"
          (is (eventually #(every? (:labels @gh) ["kanban" "lane:backlog" "lane:todo" "lane:doing" "lane:review" "lane:done"]))))

        (testing "issues with the import label or a lane label become cards; others, and pull requests, do not"
          (is (eventually #(card "o/r#1")))
          (is (= {:card/title "Tracked" :card/lane :doing :card/tags #{"kanban" "bug"}}
                 (select-keys (card "o/r#1") [:card/title :card/lane :card/tags])))
          (is (eventually #(= :done (:card/lane (card "o/r#4")))) "closed: done")
          (is (eventually #(= :done (:card/lane (card "o/r#6")))) "a lane label alone, closed: done")
          (is (nil? (db/link @dbc cid "o/r#2")))
          (is (nil? (db/link @dbc cid "o/r#3")))
          (is (nil? (db/link @dbc cid "o/r#5"))))

        (testing "moving a card writes its labels at once, and done closes the issue"
          (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/lane :done})))))
          (is (eventually #(= "closed" (get-in @gh [:issues 1 :state]))))
          (is (= ["bug" "kanban" "lane:done"] (map :name (get-in @gh [:issues 1 :labels])))))

        (testing "an edit on GitHub arrives by webhook"
          (let [d (edit-on-github! gh 1 #(assoc % :title "Renamed on GitHub"))]
            (github/deliver! reg d)
            (is (eventually #(= "Renamed on GitHub" (:card/title (card "o/r#1")))))

            (testing "; a copy of it fetched before a later rename in the app was written does not undo that"
              (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/title "Renamed in the app"})))))
              (is (eventually #(= "Renamed in the app" (get-in @gh [:issues 1 :title]))))
              (let [n (calls gh :patch "/repos/o/r/issues/1")]
                (github/deliver! reg d)
                (Thread/sleep 300)
                (is (= "Renamed in the app" (:card/title (card "o/r#1"))))
                (is (= n (calls gh :patch "/repos/o/r/issues/1")) "nothing written back")))))

        (testing "reopening moves the card out of done, to the first lane"
          (let [d (edit-on-github! gh 1 #(assoc % :state "open") :action "reopened")]
            (github/deliver! reg d)
            (is (eventually #(= :backlog (:card/lane (card "o/r#1")))))
            (is (eventually #(some #{{:name "lane:backlog"}} (get-in @gh [:issues 1 :labels])))
                "its lane goes out")

            (testing "; a reconcile's copy from before its lane went out, still labelled done, changes nothing"
              (let [n (calls gh :patch "/repos/o/r/issues/1")]
                (github/deliver! reg (assoc-in d [:payload :action] "edited"))
                (Thread/sleep 300)
                (is (= :backlog (:card/lane (card "o/r#1"))))
                (is (= "open" (get-in @gh [:issues 1 :state])))
                (is (= n (calls gh :patch "/repos/o/r/issues/1")) "nothing written back")))))

        (testing "a second edit within the same second is taken too"
          (github/deliver! reg (edit-on-github! gh 1 #(assoc % :title "First")))
          (is (eventually #(= "First" (:card/title (card "o/r#1")))))
          (github/deliver! reg (edit-on-github! gh 1 #(assoc % :title "Second") :same-second? true))
          (is (eventually #(= "Second" (:card/title (card "o/r#1"))))))

        (testing "the done lane's label on an open issue moves its card to done"
          (github/deliver! reg (edit-on-github! gh 1 #(assoc % :labels [{:name "kanban"} {:name "lane:done"}])))
          (is (eventually #(= :done (:card/lane (card "o/r#1"))))))

        (testing "a renamed label, which leaves its issues' times as they were, is caught by a full reconcile"
          (swap! gh update-in [:issues 1 :labels] (fn [ls] (mapv #(if (= "lane:done" (:name %)) {:name "lane:review"} %) ls)))
          (github/deliver! reg {:event "label" :payload {:action "edited" :repository {:full_name "o/r"}}})
          (is (eventually #(= :review (:card/lane (card "o/r#1"))))))

        (testing "an issue given the import label later is imported"
          (github/deliver! reg (edit-on-github! gh 2 #(update % :labels conj {:name "kanban"})))
          (is (eventually #(card "o/r#2"))))

        (testing "a delivery for another repo goes nowhere"
          (is (zero? (github/deliver! reg {:event "issues" :payload {:repository {:full_name "x/y"}}}))))

        (testing "one installation token is used until it expires"
          (is (= 1 (calls gh :post "/app/installations/77/access_tokens"))))

        (testing "one request is kept per list, however `since` moves"
          (is (<= (count @(:etags app)) 2)))

        (testing "once nothing changes, a reconcile is answered 304, and writes nothing"
          (let [patches (calls gh :patch "/repos/o/r/issues/1")]
            ;; each reconcile asks from the last change it saw: once that
            ;; stays put, the same request is answered from its ETag
            (is (eventually #(do (connector/reconcile-soon! e)
                                 (Thread/sleep 20)
                                 (pos? (:not-modified @gh 0)))))
            (is (= patches (calls gh :patch "/repos/o/r/issues/1")))))

        (testing "with `:import-open?`, open issues of the repo's people become cards, in the first lane"
          (connector/update! reg cid {:repo "o/r" :import-open? true})
          (is (eventually #(= :backlog (:card/lane (card "o/r#5")))))
          (is (zero? (calls gh :patch "/repos/o/r/issues/5")) "no label written back")
          (is (nil? (db/link @dbc cid "o/r#7")) "not a stranger's")
          (testing "; a new one, by webhook"
            (swap! gh assoc-in [:issues 8] (issue 8 "Opened just now" [] :author_association "OWNER"))
            (github/deliver! reg (edit-on-github! gh 8 identity :action "opened"))
            (is (eventually #(= :backlog (:card/lane (card "o/r#8")))))
            (is (zero? (calls gh :patch "/repos/o/r/issues/8"))))
          (testing "; a new first lane leaves them where they are"
            (db/update-project! dbc pid {:project/lanes [{:lane/id :todo :lane/name "To do"} {:lane/id :backlog :lane/name "Backlog"}
                                                         {:lane/id :doing :lane/name "Doing"} {:lane/id :review :lane/name "Review"}
                                                         {:lane/id :done :lane/name "Done"}]})
            (ksync/projects-changed! srv)
            (let [before (connector/running reg cid)]
              (connector/restart! reg pid)
              (is (eventually #(not (identical? before (connector/running reg cid))))))
            ;; a later change to #5 makes it listed again, with a lane-less copy
            (github/deliver! reg (edit-on-github! gh 5 #(assoc % :title "Still open")))
            (is (eventually #(= "Still open" (:card/title (card "o/r#5")))))
            (connector/reconcile-soon! (connector/running reg cid))
            (Thread/sleep 300)
            (is (= [:backlog :backlog] (map #(:card/lane (card %)) ["o/r#5" "o/r#8"])))
            (is (zero? (+ (calls gh :patch "/repos/o/r/issues/5") (calls gh :patch "/repos/o/r/issues/8")))))))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! dbc db-cfg)))))

(deftest no-done-lane-test
  ;; #56 review: a project without the done lane must not reopen closed issues
  (let [gh   (atom {:clock 10 :labels #{"kanban"}
                    :issues {1 (issue 1 "Closed one" ["kanban"] :state "closed")}})
        app  (github/app {:app-id 1 :key (.getPrivate ^java.security.KeyPair @key-pair) :http (fake-github gh) :repos #{"o/*"}})
        dbc  (db/create-conn! db-cfg)
        srv  (ksync/start dbc)
        reg  (connector/registry {:conn dbc :hub srv :reconcile-ms 600000 :factories {:github (github/factory app dbc)}})]
    (try
      (db/upsert-user! dbc {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid (:project/id (db/create-project! dbc "ann" {:project/name "P" :project/lanes [{:lane/id :todo :lane/name "To do"}
                                                                                                  {:lane/id :finished :lane/name "Finished"}]}))
            cid (:connector/id (connector/add! reg {:project pid :system :github :config {:repo "o/r"}}))
            e   (connector/running reg cid)]
        (is (eventually #(db/link @dbc cid "o/r#1")))
        ;; imported into the first lane; it names no lane, so nothing is written back
        (is (eventually #(= :todo (:card/lane (db/card @dbc (:link/card (db/link @dbc cid "o/r#1")))))))
        (connector/reconcile-soon! e)
        (Thread/sleep 300)
        (is (zero? (calls gh :patch "/repos/o/r/issues/1")))
        (is (= "closed" (get-in @gh [:issues 1 :state])) "never reopened"))
      (finally
        (connector/stop-all! reg)
        (github/shutdown! app)
        (db/release-conn! dbc db-cfg)))))

(deftest done-first-test
  ;; a project whose first lane is done must not close open issues
  (let [gh   (atom {:clock 10 :labels #{"kanban"}
                    :issues {1 (issue 1 "Open one" ["kanban"])
                             2 (issue 2 "Open, unlabelled" [] :author_association "OWNER")}})
        app  (github/app {:app-id 1 :key (.getPrivate ^java.security.KeyPair @key-pair) :http (fake-github gh) :repos #{"o/*"}})
        dbc  (db/create-conn! db-cfg)
        srv  (ksync/start dbc)
        reg  (connector/registry {:conn dbc :hub srv :reconcile-ms 600000 :factories {:github (github/factory app dbc)}})]
    (try
      (db/upsert-user! dbc {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid (:project/id (db/create-project! dbc "ann" {:project/name "P" :project/lanes [{:lane/id :done :lane/name "Done"}
                                                                                                  {:lane/id :todo :lane/name "To do"}]}))
            cid (:connector/id (connector/add! reg {:project pid :system :github :config {:repo "o/r" :import-open? true}}))
            e   (connector/running reg cid)]
        (is (eventually #(and (db/link @dbc cid "o/r#1") (db/link @dbc cid "o/r#2"))))
        (connector/reconcile-soon! e)
        (Thread/sleep 300)
        (is (= ["open" "open"] (map #(get-in @gh [:issues % :state]) [1 2])) "never closed")
        (is (zero? (+ (calls gh :patch "/repos/o/r/issues/1") (calls gh :patch "/repos/o/r/issues/2")))))
      (finally
        (connector/stop-all! reg)
        (github/shutdown! app)
        (db/release-conn! dbc db-cfg)))))
