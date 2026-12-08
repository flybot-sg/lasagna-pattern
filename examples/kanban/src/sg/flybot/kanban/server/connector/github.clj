(ns sg.flybot.kanban.server.connector.github
  "The GitHub connector (DESIGN.md §9.8): a project's cards mirrored to a
   repo's issues, through a GitHub App.

   - The App: its id, private key, webhook secret and the repos it may
     mirror are server config (`read-app-config`), never in the database.
     The server signs a JWT with the key and trades it for installation
     tokens, kept until they are about to expire.
   - A connector's `:connector/config`: `{:repo \"owner/repo\"
     :lane-labels {lane-id label} :import-label \"kanban\" :import-open?
     false :done-closes? true :done-lane :done}`. Everything but `:repo` is optional: lane
     labels are `lane:<lane>`. The repo must be one of the App's `:repos`;
     its installation is always looked up, never configured.
   - Mapping: an issue's title, body and labels are the card's title,
     body, lane and tags. A lane label gives the lane; an issue without
     one names none, so its card goes to the first lane once and stays
     where it is after. Every other label is a tag. With `:done-closes?`, a closed issue is in the done lane,
     and a card moved there closes its issue. Labels are written in one
     request, so the lane and the tags change together.
   - Import: issues with the import label or a lane label become cards.
     With `:import-open?`, so does every open issue that the repo's owner,
     a member or a collaborator opened. A linked issue stays linked
     whatever its labels.
   - Webhooks: `wrap-webhook` checks each delivery's signature and hands
     `issues` events to the connectors of that repo; a `label` event
     (a rename or a delete) makes them reconcile.

   HTTP goes through an `:http` fn (default `java-http`), so tests can
   replace GitHub."
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [com.brunobonacci.mulog :as mu]
   [jsonista.core :as json]
   [malli.core :as m]
   [malli.error :as me]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.system.db :as db])
  (:import
   [java.io InputStream]
   [java.net URI URLEncoder]
   [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers]
   [java.nio.charset StandardCharsets]
   [java.security KeyFactory MessageDigest PrivateKey Signature]
   [java.security.spec PKCS8EncodedKeySpec]
   [java.time Duration Instant]
   [java.util Base64 HexFormat]
   [java.util.concurrent Executors ThreadFactory]
   [javax.crypto Mac]
   [javax.crypto.spec SecretKeySpec]))

;;=============================================================================
;; The App's key and JWT
;;=============================================================================

(defn- der
  "A DER element: `tag`, its length, then `content`."
  ^bytes [tag ^bytes content]
  (let [n   (alength content)
        len (cond
              (< n 0x80)    [n]
              (< n 0x100)   [0x81 n]
              (< n 0x10000) [0x82 (bit-shift-right n 8) (bit-and n 0xff)]
              :else (throw (ex-info "DER content too long" {:length n})))]
    (byte-array (concat [tag] len (seq content)))))

(def ^:private rsa-algorithm
  ;; SEQUENCE { OID 1.2.840.113549.1.1.1 (rsaEncryption), NULL }
  (der 0x30 (byte-array (concat (seq (der 0x06 (byte-array [0x2a 0x86 0x48 0x86 0xf7 0x0d 0x01 0x01 0x01])))
                                [0x05 0x00]))))

(defn- pkcs1->pkcs8
  "An RSA key in PKCS#1, as GitHub's `.pem` holds it, wrapped in the PKCS#8
   structure Java reads."
  ^bytes [^bytes pkcs1]
  (der 0x30 (byte-array (concat [0x02 0x01 0x00] (seq rsa-algorithm) (seq (der 0x04 pkcs1))))))

(defn private-key
  "The RSA private key in PEM text `pem`: PKCS#1 (`BEGIN RSA PRIVATE KEY`,
   as GitHub gives it) or PKCS#8 (`BEGIN PRIVATE KEY`)."
  ^PrivateKey [^String pem]
  (let [pkcs1? (str/includes? pem "BEGIN RSA PRIVATE KEY")
        b64    (->> (str/split-lines pem) (remove #(str/starts-with? % "-----")) (map str/trim) str/join)
        der    (.decode (Base64/getDecoder) b64)]
    (.generatePrivate (KeyFactory/getInstance "RSA")
                      (PKCS8EncodedKeySpec. (if pkcs1? (pkcs1->pkcs8 der) der)))))

(defn- b64url ^String [^bytes b]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) b))

(defn app-jwt
  "A JWT for App `app-id`, signed with `key`, valid from a minute before
   `now-s` (epoch seconds, for clock drift) for 9 minutes; GitHub takes at
   most 10."
  [app-id ^PrivateKey key now-s]
  (let [input (str (b64url (.getBytes "{\"alg\":\"RS256\",\"typ\":\"JWT\"}" StandardCharsets/UTF_8)) "."
                   (b64url (json/write-value-as-bytes {:iat (- now-s 60) :exp (+ now-s 540) :iss (str app-id)})))
        sig   (doto (Signature/getInstance "SHA256withRSA")
                (.initSign key)
                (.update (.getBytes input StandardCharsets/UTF_8)))]
    (str input "." (b64url (.sign sig)))))

(defn- private-key* [path] (private-key (slurp path)))

(defn read-app-config
  "The App's config from the EDN file at `path`: `{:app-id n :private-key
   \"path/to/key.pem\" :webhook-secret \"...\" :repos #{\"owner/repo\"
   \"owner/*\"}}`. Returns `{:app-id :key :webhook-secret :repos}`, `:key`
   the private key read. `:repos` are the repos connectors may mirror, `*`
   any repo of that owner: a project's admin may connect only those, as
   the App may be installed on repos they should not read. Without it,
   none."
  [path]
  (let [{:keys [app-id private-key webhook-secret repos]} (edn/read-string (slurp path))]
    (when-not (and app-id private-key)
      (throw (ex-info "The GitHub App config needs :app-id and :private-key" {:path path})))
    {:app-id         app-id
     :key            (private-key* private-key)
     :webhook-secret (not-empty webhook-secret)
     :repos          (set repos)}))

(defn repo-allowed?
  "Is `repo` one of `repos`, `owner/repo` or `owner/*`? Case-insensitive,
   as GitHub's names are."
  [repos repo]
  (let [repo  (str/lower-case repo)
        owner (first (str/split repo #"/"))]
    (boolean (some #(let [r (str/lower-case %)] (or (= r repo) (= r (str owner "/*")))) repos))))

^:rct/test
(comment
  (repo-allowed? #{"Acme/Web"} "acme/web") ;=> true
  (repo-allowed? #{"acme/*"} "Acme/api") ;=> true
  (repo-allowed? #{"acme/web"} "acme/api") ;=> false
  (repo-allowed? #{"acme/*"} "other/web") ;=> false
  (repo-allowed? nil "acme/web") ;=> false
  )

;;=============================================================================
;; HTTP
;;=============================================================================

(def ^:private http-client
  (delay (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofSeconds 10)) .build)))

(defn java-http
  "Blocking HTTP: `{:method :get :url u :headers {} :body s}` to `{:status
   :headers {lower-case-name value} :body s}`."
  [{:keys [method url headers body]}]
  (let [b    (reduce (fn [^java.net.http.HttpRequest$Builder b [k v]] (.header b k v))
                     (-> (HttpRequest/newBuilder (URI/create url)) (.timeout (Duration/ofSeconds 30)))
                     headers)
        req  (.build (.method ^java.net.http.HttpRequest$Builder b
                              (str/upper-case (name method))
                              (if body (HttpRequest$BodyPublishers/ofString body) (HttpRequest$BodyPublishers/noBody))))
        resp ^HttpResponse (.send ^HttpClient @http-client req (HttpResponse$BodyHandlers/ofString))]
    {:status  (.statusCode resp)
     :headers (into {} (map (fn [[k vs]] [(str/lower-case k) (first vs)])) (.map (.headers resp)))
     :body    (.body resp)}))

(def ^:private api-url "https://api.github.com")

(defn- next-link
  "The `rel=\"next\"` URL of a `Link` header, or nil."
  [link]
  (some->> link (re-find #"<([^>]+)>;\s*rel=\"next\"") second))

(defn- call
  "One API request; the parsed body, or throws with the status. A `:get`
   answered 304 (`If-None-Match`, see `get-all`) is `::not-modified`."
  [{:keys [http]} token method url & [{:keys [body etag]}]]
  (let [{:keys [status headers] :as resp}
        (http {:method  method
               :url     (if (str/starts-with? url "http") url (str api-url url))
               :headers (cond-> {"Accept"               "application/vnd.github+json"
                                 "X-GitHub-Api-Version" "2022-11-28"
                                 "User-Agent"           "flybot-kanban"
                                 "Authorization"        (str "Bearer " token)}
                          body (assoc "Content-Type" "application/json")
                          etag (assoc "If-None-Match" etag))
               :body    (some-> body json/write-value-as-string)})]
    (cond
      (= 304 status) ::not-modified
      (<= 200 status 299) {:body    (some-> (:body resp) not-empty (json/read-value json/keyword-keys-object-mapper))
                           :etag    (get headers "etag")
                           :next    (next-link (get headers "link"))}
      :else (throw (ex-info (str "GitHub answered " status " to " (str/upper-case (name method)) " " url)
                            {:type :http :status status :body (:body resp)})))))

;;=============================================================================
;; The App: tokens, background work
;;=============================================================================

(defn app
  "A GitHub App to run connectors with: `{:app-id :key :webhook-secret}`
   (see `read-app-config`), plus `:http` (default `java-http`) and `:now`,
   a fn of epoch milliseconds (default the clock)."
  [{:keys [http now] :or {http java-http now #(System/currentTimeMillis)} :as cfg}]
  (let [threads (reify ThreadFactory
                  (newThread [_ r] (doto (Thread. ^Runnable r "github-connector") (.setDaemon true))))]
    (assoc cfg :http http :now now
           :tokens (atom {})          ; installation id -> {:token :expires-ms}
           :installations (atom {})   ; repo -> installation id
           :etags (atom {})           ; list, without `since` -> {:url :etag :page}
           ;; reads run side by side; writes one at a time, as GitHub asks
           ;; of mutating requests (its secondary rate limit)
           :pool (Executors/newCachedThreadPool threads)
           :writer (Executors/newSingleThreadExecutor threads))))

(defn shutdown!
  "Stop `app`'s threads, e.g. when the server stops."
  [{:keys [pool writer]}]
  (.shutdownNow ^java.util.concurrent.ExecutorService pool)
  (.shutdownNow ^java.util.concurrent.ExecutorService writer))

(defn- jwt [{:keys [app-id key now]}]
  (app-jwt app-id key (quot (now) 1000)))

(defn- installation-id
  "The installation of the App on `repo`, looked up once."
  [{:keys [installations] :as app} {:keys [repo]}]
  (or (get @installations repo)
      (let [id (-> (call app (jwt app) :get (str "/repos/" repo "/installation")) :body :id)]
        (swap! installations assoc repo id)
        id)))

(defn- token
  "An installation token for `config`'s repo, kept until 5 minutes before
   it expires. Fetched one at a time: callers at once share one."
  [{:keys [tokens now] :as app} config]
  (locking tokens
    (let [inst (installation-id app config)
          {t :token exp :expires-ms} (get @tokens inst)]
      (if (and t (< (now) (- exp 300000)))
        t
        (let [{:keys [token expires_at]} (:body (call app (jwt app) :post (str "/app/installations/" inst "/access_tokens")))]
          (swap! tokens assoc inst {:token token :expires-ms (.toEpochMilli (Instant/parse expires_at))})
          token)))))

(defn- in-background
  "Run `f` off the connector's thread, on `executor` (`:pool` for reads,
   `:writer` for writes), calling `cb` with `{:result r}` or `{:error e}`:
   GitHub's answers can take seconds."
  [executor cb f]
  (.execute ^java.util.concurrent.ExecutorService executor
            #(cb (try {:result (f)}
                      (catch Throwable t
                        {:error (merge {:type :exception :message (ex-message t)}
                                       (select-keys (ex-data t) [:type :status]))})))))

(defn- get-all
  "Every page of a list at `url`. A list that fits one page, unchanged
   since the same request last time, is answered 304 (`If-None-Match`, free
   of GitHub's rate limit) and taken from then. One request is kept per
   list, `key` (its URL without `since`), so nothing piles up as `since`
   moves; a list of several pages is not kept, as a change past page one
   leaves page one's ETag as it was."
  [{:keys [etags] :as app} token key url]
  (let [kept       (get @etags key)
        first-page (call app token :get url {:etag (when (= url (:url kept)) (:etag kept))})]
    (if (= ::not-modified first-page)
      [(:page kept)]
      (let [pages (loop [pages [(:body first-page)] next (:next first-page)]
                    (if next
                      (let [p (call app token :get next)]
                        (recur (conj pages (:body p)) (:next p)))
                      pages))]
        (if (and (:etag first-page) (= 1 (count pages)))
          (swap! etags assoc key {:url url :etag (:etag first-page) :page (first pages)})
          (swap! etags dissoc key))
        pages))))

;;=============================================================================
;; Mapping: pure
;;=============================================================================

(def attrs #{:card/title :card/body :card/lane :card/tags})

(defn- lane-label [{:keys [lane-labels]} lane]
  (when lane (get lane-labels lane (str "lane:" (name lane)))))

(defn- label-lane
  "The lane label `label` names, or nil: one of `:lane-labels`, or any
   `lane:<lane>`."
  [{:keys [lane-labels]} label]
  (or (some (fn [[lane l]] (when (= l label) lane)) lane-labels)
      (when (str/starts-with? label "lane:") (keyword (subs label 5)))))

(defn resolve-config
  "`config` with its defaults: `:import-label` \"kanban\", `:done-lane`
   `:done`, `:done-closes?` true, `:lane-labels` `lane:<lane>` for each of
   `lanes`. `:done-closes?` is off when the done lane is not among
   `lanes`, or is the first: a closed issue would land in the first lane
   and be reopened, or an open one without a lane label in done and be
   closed."
  [config lanes]
  (let [c (merge {:import-label "kanban" :done-lane :done :done-closes? true}
                 config
                 {:lane-labels (merge (into {} (map (fn [l] [l (str "lane:" (name l))])) lanes)
                                      (:lane-labels config))})]
    (cond-> c
      (or (not (some #{(:done-lane c)} lanes)) (= (:done-lane c) (first lanes)))
      (assoc :done-closes? false))))

(defn- epoch-ms [s] (some-> s Instant/parse .toEpochMilli))

(defn issue-ref [repo number] (str repo "#" number))

(defn- ref-number [ref] (parse-long (subs ref (inc (str/last-index-of ref "#")))))

(def ^:private openers
  "Who may open an issue that `:import-open?` imports: not anyone, on a
   public repo."
  #{"OWNER" "MEMBER" "COLLABORATOR"})

(defn issue->item
  "GitHub `issue` of `config`'s repo as a connector item. An issue
   without a lane label, and not closed into done, names no lane
   (`:no-lane?`): it is imported into the first lane with no label
   written back, and its card stays where it is after.
   `reopened?`: the issue was just reopened (a webhook's `reopened`
   action), so it leaves done for the first lane, whether its label still
   names done or it has none; an open issue given the done lane's label
   otherwise moves its card to done. A reopen seen only by a reconcile,
   its webhook missed, leaves the card in done until the issue is given
   another lane label: a reconcile lists the issue in done while its
   label still names done, and as naming no lane once it has none, which
   keeps the card's lane. Its other labels never move it."
  ([config issue] (issue->item config issue false))
  ([{:keys [repo import-label import-open? done-lane done-closes?] :as config}
    {:keys [number title body state labels updated_at author_association]} reopened?]
  (let [names    (map :name labels)
        labelled (some #(label-lane config %) names)
        open?    (= "open" state)
        listed   (if (and done-closes? (= "closed" state)) done-lane labelled)
        ;; out of done, to the first lane
        leaves?  (and done-closes? reopened? (or (nil? listed) (= listed done-lane)))
        fields   {:card/title title
                  :card/body  (not-empty body)
                  :card/lane  listed
                  :card/tags  (into #{} (remove #(label-lane config %)) names)}]
    (cond-> {:ref       (issue-ref repo number)
             :remote-at (epoch-ms updated_at)
             :import?   (boolean (or (some #{import-label} names) labelled
                                     (and import-open? open? (openers author_association))))
             :fields    fields}
      ;; a reconcile, not knowing it was reopened, lists it in done
      (and leaves? listed)        (assoc :fields (assoc fields :card/lane nil) :listed fields)
      (and (not leaves?) (nil? listed)) (assoc :no-lane? true)))))

(defn event-items
  "The items of webhook delivery `{:event name :payload body}` for
   `config`'s repo: those of an `issues` event, but for a deleted or
   transferred issue, which leaves its card as it is."
  [{:keys [repo] :as config} {:keys [event payload]}]
  (let [{:keys [action issue repository]} payload]
    (if (and (= "issues" event) issue
             (= (str/lower-case repo) (str/lower-case (str (:full_name repository))))
             (not (#{"deleted" "transferred"} action)))
      [(issue->item config issue (= "reopened" action))]
      [])))

(defn issue-patch
  "The issue update writing card `fields`: title, body, every label at
   once, and with `:done-closes?` the state."
  [{:keys [done-lane done-closes?] :as config} {:card/keys [title body lane tags]}]
  (cond-> {:title  title
           :body   (or body "")
           :labels (vec (sort (cond-> (set tags) (lane-label config lane) (conj (lane-label config lane)))))}
    done-closes? (assoc :state (if (= lane done-lane) "closed" "open"))))

^:rct/test
(comment
  (def cfg (resolve-config {:repo "o/r"} [:backlog :doing :done]))
  (:lane-labels cfg) ;=> {:backlog "lane:backlog" :doing "lane:doing" :done "lane:done"}

  (def issue {:number 7 :title "Fix it" :body "" :state "open" :updated_at "2026-12-06T05:00:00Z"
              :labels [{:name "lane:doing"} {:name "bug"} {:name "kanban"}]})
  (issue->item cfg issue)
  ;=> {:ref "o/r#7" :remote-at 1796533200000 :import? true
  ;    :fields {:card/title "Fix it" :card/body nil :card/lane :doing :card/tags #{"bug" "kanban"}}}

  ;; closed is done; reopened leaves the done lane; the done label on an open issue is done
  (-> (issue->item cfg (assoc issue :state "closed")) :fields :card/lane) ;=> :done
  (-> (issue->item cfg (assoc issue :labels [{:name "lane:done"}]) true) :fields :card/lane) ;=> nil
  (-> (issue->item cfg (assoc issue :labels [{:name "lane:done"}]) true) :listed :card/lane) ;=> :done
  (-> (issue->item cfg (assoc issue :labels [{:name "lane:done"}])) :fields :card/lane) ;=> :done
  ;; no lane label: names none, but closed (done) or just reopened (the first lane)
  (:no-lane? (issue->item cfg (assoc issue :labels []))) ;=> true
  (:no-lane? (issue->item cfg (assoc issue :labels [] :state "closed"))) ;=> nil
  (:no-lane? (issue->item cfg (assoc issue :labels []) true)) ;=> nil
  ;; a project without the done lane: closing is not mirrored
  (:done-closes? (resolve-config {:repo "o/r"} [:todo :finished])) ;=> false
  ;; ... or the first: an open issue without a lane label would be closed
  (:done-closes? (resolve-config {:repo "o/r"} [:done :todo])) ;=> false

  ;; no import label, no lane label: not imported, unless open, opened by
  ;; the repo's people, with `:import-open?`; in the first lane
  (def bug (assoc issue :labels [{:name "bug"}] :author_association "COLLABORATOR"))
  (:import? (issue->item cfg bug)) ;=> false
  (:import? (issue->item (assoc cfg :import-open? true) bug)) ;=> true
  ((juxt (comp :card/lane :fields) :no-lane?) (issue->item (assoc cfg :import-open? true) bug)) ;=> [nil true]
  (:import? (issue->item (assoc cfg :import-open? true) (assoc bug :author_association "NONE"))) ;=> false
  (:import? (issue->item (assoc cfg :import-open? true) (assoc bug :state "closed"))) ;=> false
  ;; a lane label alone imports, closed too
  (:import? (issue->item cfg (assoc issue :labels [{:name "lane:doing"}] :state "closed"))) ;=> true

  (issue-patch cfg {:card/title "Fix it" :card/body nil :card/lane :done :card/tags #{"bug"}})
  ;=> {:title "Fix it" :body "" :labels ["bug" "lane:done"] :state "closed"}

  ;; the repo's name in any case
  (= [(issue->item cfg issue)]
     (event-items cfg {:event "issues" :payload {:action "edited" :issue issue :repository {:full_name "O/R"}}})) ;=> true
  (event-items cfg {:event "issues" :payload {:action "deleted" :issue issue :repository {:full_name "o/r"}}}) ;=> []
  (event-items cfg {:event "label" :payload {:action "deleted" :repository {:full_name "o/r"}}}) ;=> []
  )

;;=============================================================================
;; The connector
;;=============================================================================

(defn- iso-seconds
  "`since`, epoch milliseconds, as GitHub's `since` takes it: whole seconds.
   GitHub's `since` includes that second, so nothing is missed."
  [since]
  (str (.truncatedTo (Instant/ofEpochMilli since) java.time.temporal.ChronoUnit/SECONDS)))

(defn- list-items [app {:keys [repo] :as config} since]
  (let [base  (str "/repos/" repo "/issues?state=all&sort=updated&direction=asc&per_page=100")
        url   (str base (when since (str "&since=" (URLEncoder/encode (iso-seconds since) "UTF-8"))))
        items (->> (get-all app (token app config) base url)
                   (apply concat)
                   (remove :pull_request)
                   (mapv #(issue->item config %)))]
    {:items items
     :at    (reduce max (or since 0) (keep :remote-at items))}))

(defn- write-issue! [app {:keys [repo] :as config} ref fields]
  (call app (token app config) :patch (str "/repos/" repo "/issues/" (ref-number ref)) {:body (issue-patch config fields)})
  :ok)

(defn- ensure-labels!
  "Create the lane labels and the import label `config`'s repo lacks."
  [app {:keys [repo lane-labels import-label] :as config}]
  (let [t      (token app config)
        url    (str "/repos/" repo "/labels?per_page=100")
        have   (into #{} (comp cat (map :name)) (get-all app t url url))
        wanted (cond-> (set (vals lane-labels)) import-label (conj import-label))]
    (doseq [l (remove have wanted)]
      (call app t :post (str "/repos/" repo "/labels")
            {:body {:name l :color (if (= l import-label) "0e8a16" "c5def5")
                    :description (if (= l import-label) "Mirrored to the kanban board" "Kanban lane")}})
      (mu/log ::label-created :repo repo :label l))))

(defrecord GitHub [app config]
  connector/Connector
  (mirrored [_] attrs)
  (inbound [_ event] (event-items config event))
  (outbound! [_ ref fields cb] (in-background (:writer app) cb #(write-issue! app config ref fields)))
  (reconcile! [_ since cb] (in-background (:pool app) cb #(list-items app config since))))

(def config-schema
  "A connector's `:connector/config`. No segment of the repo starts with a
   dot, so none is `.` or `..`: it goes into API paths."
  (m/schema
   [:map {:closed true}
    [:repo [:re {:error/message "should be owner/repo"} #"^[A-Za-z0-9_-][A-Za-z0-9_.-]*/[A-Za-z0-9_-][A-Za-z0-9_.-]*$"]]
    [:lane-labels {:optional true} [:map-of :keyword [:string {:min 1 :max 50}]]]
    [:import-label {:optional true} [:string {:min 1 :max 50}]]
    [:import-open? {:optional true} :boolean]
    [:done-closes? {:optional true} :boolean]
    [:done-lane {:optional true} :keyword]]))

(defn factory
  "The `:github` connector factory for `connector/registry`: `(fn
   [connector] impl)`, running on `app` (see `app`), with `conn` to read the
   project's lanes. A config outside `config-schema`, or a repo not among
   the App's `:repos`, is refused. The repo's missing labels are created in
   the background."
  [app conn]
  (fn [{:connector/keys [id project config] :as connector}]
    (when-let [problem (m/explain config-schema config)]
      (throw (ex-info (str "Invalid GitHub connector config: "
                           (str/join "; " (for [[k v] (me/humanize problem)]
                                            (str (name k) " " (if (vector? v) (str/join ", " (map str v)) (pr-str v))))))
                      {:type :invalid :connector id})))
    (when-not (repo-allowed? (:repos app) (:repo config))
      (throw (ex-info (str (:repo config) " is not among the repos this server's GitHub App may mirror")
                      {:type :invalid :connector id :repo (:repo config)})))
    (let [lanes  (map :lane/id (:project/lanes (db/project @conn project)))
          config (resolve-config config lanes)]
      (when (and (not (false? (:done-closes? (:connector/config connector))))
                 (not (:done-closes? config)))
        (mu/log ::done-closes-off :connector id :done-lane (:done-lane config)
                :reason "the project has no such lane, or it is the first: closing issues is not mirrored"))
      (in-background (:writer app) #(when-let [e (:error %)] (mu/log ::labels-failed :connector id :error e))
                     #(ensure-labels! app config))
      (->GitHub app config))))

^:rct/test
(comment
  ;; a config it cannot run is refused before anything starts
  ((factory nil nil) {:connector/id "k" :connector/config {:repo "not a repo"}})
  ;throws=>> {:error/message "Invalid GitHub connector config: repo should be owner/repo"}
  ((factory nil nil) {:connector/id "k" :connector/config {:repo "o/r" :colour "red"}})
  ;throws=>> {:error/data {:type :invalid}}
  ;; no `.` or `..`, which would leave the repo's API paths
  ((factory nil nil) {:connector/id "k" :connector/config {:repo "../.."}})
  ;throws=>> {:error/message "Invalid GitHub connector config: repo should be owner/repo"}
  ((factory nil nil) {:connector/id "k" :connector/config {:repo "o/.."}})
  ;throws=>> {:error/data {:type :invalid}}
  ;; the installation is never taken from the config
  ((factory nil nil) {:connector/id "k" :connector/config {:repo "o/r" :installation-id 1}})
  ;throws=>> {:error/data {:type :invalid}}
  ;; a repo the App's config does not list
  ((factory {:repos #{"o/r"}} nil) {:connector/id "k" :connector/config {:repo "victim/private"}})
  ;throws=>> {:error/message "victim/private is not among the repos this server's GitHub App may mirror"}
  )

;;=============================================================================
;; Webhooks
;;=============================================================================

(defn valid-signature?
  "Is `signature`, an `X-Hub-Signature-256` header, the HMAC-SHA256 of
   `body` (bytes) with `secret`? Compared in constant time."
  [^String secret ^bytes body signature]
  (boolean
   (when (and secret (string? signature) (str/starts-with? signature "sha256="))
     (let [mac (doto (Mac/getInstance "HmacSHA256")
                 (.init (SecretKeySpec. (.getBytes secret StandardCharsets/UTF_8) "HmacSHA256")))
           expected (.formatHex (HexFormat/of) (.doFinal mac body))]
       (MessageDigest/isEqual (.getBytes expected StandardCharsets/UTF_8)
                              (.getBytes (subs signature 7) StandardCharsets/UTF_8))))))

(defn deliver!
  "Hand webhook delivery `{:event :payload}` to the running GitHub
   connectors of `reg` whose repo it is about: an `issues` event to
   `receive!`, a `label` event (a label renamed or deleted, changing many
   issues) to a reconcile. Returns how many it went to."
  [reg {:keys [payload event] :as delivery}]
  (let [repo    (some-> payload :repository :full_name str/lower-case)
        targets (filter #(and (= :github (:system %))
                              (= repo (some-> % :config :repo str/lower-case)))
                        (connector/running reg))]
    (doseq [e targets]
      (if (= "label" event)
        ;; a label renamed or deleted does not change its issues' times
        (connector/reconcile-soon! e {:all? true})
        (connector/receive! e delivery)))
    (count targets)))

(defn- text [status body]
  {:status status :headers {"Content-Type" "text/plain"} :body body})

(defn webhook-handler
  "A Ring handler for GitHub's deliveries: refused unless signed with
   `secret`, then parsed and handed to `deliver` (a fn of `{:event
   :payload}`)."
  [{:keys [secret deliver]}]
  (fn [{:keys [headers body]}]
    (let [bytes (if (instance? InputStream body) (.readAllBytes ^InputStream body) (.getBytes (str body) StandardCharsets/UTF_8))
          event (get headers "x-github-event")]
      (cond
        (not secret)
        (text 503 "No webhook secret is configured")

        (not (valid-signature? secret bytes (get headers "x-hub-signature-256")))
        (do (mu/log ::bad-signature :event event :delivery (get headers "x-github-delivery"))
            (text 401 "Bad signature"))

        (= "ping" event)
        (text 200 "pong")

        :else
        (let [form?   (some-> (get headers "content-type") (str/starts-with? "application/x-www-form-urlencoded"))
              json    (if form?
                        ;; the App's other content type: the JSON in a `payload` field
                        (some->> (str/split (String. ^bytes bytes StandardCharsets/UTF_8) #"&")
                                 (some #(when (str/starts-with? % "payload=") (subs % 8)))
                                 (#(java.net.URLDecoder/decode ^String % "UTF-8")))
                        bytes)
              payload (json/read-value json json/keyword-keys-object-mapper)]
          (deliver {:event event :payload payload})
          (text 202 "Accepted"))))))

(defn wrap-webhook
  "Serve GitHub's deliveries at `path` (POST), before any session or
   authentication: they are authenticated by their signature. Options of
   `webhook-handler`."
  [handler {:keys [path] :as opts}]
  (let [hook (webhook-handler opts)]
    (fn [request]
      (if (and (= path (:uri request)) (= :post (:request-method request)))
        (hook request)
        (handler request)))))
