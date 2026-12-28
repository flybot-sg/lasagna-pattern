(ns sg.flybot.lasagna.remote.http-test
  "Tests for HTTP transport implementation"
  (:require
   [clojure.test :refer [deftest is testing]]
   [malli.core :as m]
   [ring.adapter.jetty :as jetty]
   [sg.flybot.lasagna.collection :as coll]
   [sg.flybot.lasagna.pattern.malli :as pm]
   [sg.flybot.lasagna.remote :as remote]
   [sg.flybot.lasagna.remote.client :as client]
   [sg.flybot.lasagna.remote.format :as format]
   [sg.flybot.lasagna.remote.http :as http]
   [sg.flybot.lasagna.remote.malli :as rm]))

;;=============================================================================
;; Encoding Tests
;;=============================================================================

(deftest transit-json-roundtrip-test
  (testing "transit-json encoding/decoding"
    (let [data {:pattern '{:x ?x} :params {:a 1}}
          result (-> data (http/encode :transit-json) (http/decode :transit-json))]
      (is (= {:x '?x} (:pattern result)))
      (is (= {:a 1} (:params result))))))

(deftest transit-msgpack-roundtrip-test
  (testing "transit-msgpack encoding/decoding"
    (let [data {:data {:name "Alice"} :vars {'n "Alice"}}
          result (-> data (http/encode :transit-msgpack) (http/decode :transit-msgpack))]
      (is (= {:name "Alice"} (:data result)))
      (is (= "Alice" (get (:vars result) 'n))))))

(deftest edn-roundtrip-test
  (testing "edn encoding/decoding"
    (let [data {:pattern '{:user {:name ?n}}}
          result (-> data (http/encode :edn) (http/decode :edn))]
      (is (= '{:user {:name ?n}} (:pattern result))))))

;;=============================================================================
;; Handler Tests
;;=============================================================================

;; Single api-fn exercises: reads, mutations, error detection, schema.
;; - :public     → read-only collection
;; - :guarded    → wrap-mutable with ownership check (update returns an error)
;; - :private    → role-gated error branch (like with-role returning an error)
;; - :restricted → has schema (only :name key declared)

(def test-api
  (let [src (coll/atom-source {:initial [{:id 1 :name "Alice"} {:id 2 :name "Bob"}]})
        items (coll/collection src)
        guarded (coll/wrap-mutable items
                                   (fn [coll query value]
                                     (if (some? query)
                                       (coll/error :forbidden "Not yours")
                                       (coll/mutate! coll query value))))]
    (fn [_req]
      {:data   {:public     {:items (coll/read-only items)}
                :guarded    {:items guarded}
                :private    (coll/error :forbidden "Not authorized")
                :restricted {:name "Alice" :secret "s3cret"}}
       :schema {:public :any :guarded :any :private :any
                :restricted {:name :string}}
       :errors {:codes {:forbidden 403}}})))

(def test-handler (http/make-handler test-api))

(defn pull-request [pattern]
  {:request-method :post
   :uri "/api"
   :headers {"content-type" "application/transit+json"
             "accept" "application/transit+json"}
   :body (http/encode {:pattern pattern} :transit-json)})

(defn decode-body [resp]
  (http/decode (:body resp) :transit-json))

;;--- routing ---

(deftest successful-pull-test
  (testing "Single read returns 200 with vars"
    (let [resp (test-handler (pull-request '{:public {:items ?all}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (vector? (get body 'all)) "Items bound to ?all")
      (is (nil? (:errors body)) "No errors on full success")))

  (testing "Multiple read paths return 200 with all vars"
    (let [resp (test-handler (pull-request '{:public {:items ?all} :restricted {:name ?n}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (vector? (get body 'all)) "Items bound to ?all")
      (is (= "Alice" (get body 'n)) "Name bound to ?n")
      (is (nil? (:errors body)) "No errors on full success"))))

(deftest schema-introspection-test
  (testing "GET /api/_schema returns 200"
    (let [resp (test-handler {:request-method :get
                              :uri "/api/_schema"
                              :headers {"accept" "application/transit+json"}})]
      (is (= 200 (:status resp)))))
  (testing "a schema in the properties of another goes out as its form"
    (let [handler (http/make-handler
                   (constantly {:schema (pm/schema [:vector {:key (m/schema [:map [:id :int]])} :map])}))
          resp    (handler {:request-method :get
                            :uri "/api/_schema"
                            :headers {"accept" "application/transit+json"}})]
      (is (= [:vector {:key [:map [:id :int]]} :map] (:schema (decode-body resp))))))
  (testing "a schema that a pull refuses is a 500, no schema a 404"
    (is (= [[500 :execution-error] [500 :execution-error] [404 :not-found]]
           (for [api  [{:schema [:map [:id :int]]} {:schema nil} {}]
                 :let [resp ((http/make-handler (constantly api))
                             {:request-method :get
                              :uri "/api/_schema"
                              :headers {"accept" "application/transit+json"}})]]
             [(:status resp) (-> (decode-body resp) :errors first :code)])))))

(deftest method-not-allowed-test
  (testing "GET /api returns 405"
    (let [resp (test-handler {:request-method :get
                              :uri "/api"
                              :headers {"accept" "application/transit+json"}})]
      (is (= 405 (:status resp))))))

(deftest not-found-test
  (testing "Unknown path returns 404"
    (let [resp (test-handler {:request-method :get
                              :uri "/other"
                              :headers {"accept" "application/transit+json"}})]
      (is (= 404 (:status resp))))))

(deftest content-negotiation-test
  (testing "Response respects Accept header"
    (is (= "application/transit+msgpack"
           (get-in (test-handler {:request-method :get
                                  :uri "/api/_schema"
                                  :headers {"accept" "application/transit+msgpack"}})
                   [:headers "Content-Type"])))
    (is (= "application/edn"
           (get-in (test-handler {:request-method :get
                                  :uri "/api/_schema"
                                  :headers {"accept" "application/edn"}})
                   [:headers "Content-Type"])))))

;;--- read errors ---

(deftest read-error-single-path-403-test
  (testing "Single error path returns HTTP 403 with error detail"
    (let [resp (test-handler (pull-request '{:private {:items ?all}}))
          body (decode-body resp)]
      (is (= 403 (:status resp)))
      (is (= :forbidden (get-in body [:errors 0 :code])))
      (is (= [:private] (get-in body [:errors 0 :path]))))))

(deftest read-error-partial-success-200-test
  (testing "Multi-path with one error returns HTTP 200 with vars and errors"
    (let [resp (test-handler (pull-request '{:public {:items ?all} :private {:items ?s}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (vector? (get body 'all)) "Successful branch returns vars")
      (is (= 1 (count (:errors body))) "Error reported exactly once")
      (is (= :forbidden (get-in body [:errors 0 :code])) "Error branch reported")
      (is (= [:private] (get-in body [:errors 0 :path]))))))

(deftest read-error-all-paths-error-403-test
  (testing "All paths with error returns HTTP 403 with all errors"
    (let [all-error-api (fn [_req]
                          {:data   {:a (coll/error :forbidden "No")
                                    :b (coll/error :forbidden "No")}
                           :errors {:codes {:forbidden 403}}})
          handler (http/make-handler all-error-api)
          resp (handler (pull-request '{:a {:x ?x} :b {:y ?y}}))
          body (decode-body resp)]
      (is (= 403 (:status resp)))
      (is (= 2 (count (:errors body))) "Both error paths reported")
      (is (= #{[:a] [:b]} (set (map :path (:errors body))))))))

(deftest read-nested-error-403-test
  (testing "Nested error detected recursively returns 403"
    (let [api (fn [_req]
                {:data   {:section {:ok {:name "Alice"}
                                    :denied (coll/error :forbidden "No")}}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:section {:denied {:name ?n}}}))]
      (is (= 403 (:status resp))))))

(deftest read-nested-error-partial-success-200-test
  (testing "Sibling of nested error returns 200 with vars and errors"
    (let [api (fn [_req]
                {:data   {:section {:ok {:name "Alice"}
                                    :denied (coll/error :forbidden "No")}}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:section {:ok {:name ?n} :denied {:name ?d}}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (= "Alice" (get body 'n)) "Successful branch returns vars")
      (is (= 1 (count (:errors body))) "Error reported exactly once")
      (is (= :forbidden (get-in body [:errors 0 :code])) "Error branch reported")
      (is (= [:section :denied] (get-in body [:errors 0 :path]))))))

(deftest read-role-denied-nested-pattern-403-test
  (testing "Role-gate error in plain data with pattern nesting past it returns 403 at the role path"
    (let [api (fn [_req]
                {:data   {:member (coll/error :forbidden "Role :member required")}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:member {:posts/history {{:post/id 1} ?versions}}}))
          body (decode-body resp)]
      (is (= 403 (:status resp)))
      (is (= :forbidden (get-in body [:errors 0 :code])))
      (is (= [:member] (get-in body [:errors 0 :path])))))

  (testing "Deeper nesting past the role key still returns 403 at the role path"
    (let [api (fn [_req]
                {:data   {:section {:admin (coll/error :forbidden "No")}}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:section {:admin {:items {:all ?all}}}}))
          body (decode-body resp)]
      (is (= 403 (:status resp)))
      (is (= [:section :admin] (get-in body [:errors 0 :path])))))

  (testing "Partial success: sibling role succeeds, denied role reported exactly once"
    (let [api (fn [_req]
                {:data   {:guest  {:posts [{:post/id 1 :post/title "Hello"}]}
                          :member (coll/error :forbidden "Role :member required")}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request
                         '{:guest {:posts ?p}
                           :member {:posts/history {{:post/id 1} ?versions}}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (vector? (get body 'p)) "Guest branch returns posts")
      (is (= 1 (count (:errors body))) "Denied role reported exactly once")
      (is (= [:member] (get-in body [:errors 0 :path]))))))

(deftest read-schema-violation-403-test
  (testing "Accessing undeclared schema key returns 403"
    (let [resp (test-handler (pull-request '{:restricted {:secret ?s}}))]
      (is (= 403 (:status resp))))))

(deftest schema-trims-response-test
  (let [items   (coll/collection (coll/atom-source {:initial [{:id 1 :name "Alice" :age 30}]}))
        handler (http/make-handler (fn [_req]
                                     {:data   {:items items}
                                      :schema {:items (pm/schema [:vector [:map [:id :int] [:name :string]]])}}))]
    (testing "A read returns only the declared keys of a bound collection"
      (is (= [{:id 1 :name "Alice"}]
             (get (decode-body (handler (pull-request '{:items ?all}))) 'all))))
    (testing "A write returns only the declared keys of the entity"
      (let [handler (http/make-handler (fn [_req]
                                         {:data   {:items items}
                                          :schema {:items (pm/schema [:map-of :any [:map [:id :int] [:name :string]]])}}))]
        (is (= {:name "Carol"}
               (-> (handler (pull-request '{:items {[nil {:name "Carol" :age 40}] ?c}}))
                   decode-body
                   (get 'c)
                   (dissoc :id))))))))

(deftest write-schema-apart-from-read-schema-test
  (let [users  (coll/collection (coll/atom-source {:initial [{:id 1 :name "Ann" :email "ann@x" :password "old"}]}))
        query  [:map {:closed true} [:id :int]]
        value  [:map {:closed true} [:name {:optional true} :string] [:password {:optional true} :string]]
        keys   [:orn [:read query] [:update [:tuple query value]]]
        schema (fn [entity] [:map [:users [:or [:vector entity] [:map-of keys entity]]]])
        api    (constantly
                {:data   {:member {:users users} :admin {:users users}}
                 :schema {:member (pm/schema (schema [:map [:id :int] [:name :string]]))
                          :admin  (pm/schema (schema [:map [:id :int] [:name :string] [:email :string]]))}})
        pull   (partial remote/execute api)]
    (testing "A field the writes declare and the entity does not is stored, and never read back"
      (is (= '{u {:id 1 :name "Ann"}} (pull '{:member {:users {[{:id 1} {:password "new"}] ?u}}})))
      (is (= "new" (:password (get users {:id 1})))))
    (testing "A read-back or a read that names it is refused, and the write does not run"
      (is (= [:schema-violation :schema-violation]
             (map #(-> (pull %) :errors first :code)
                  '[{:member {:users {[{:id 1} {:password "x"}] {:password ?p}}}}
                    {:member {:users {{:id 1} {:password ?p}}}}])))
      (is (= "new" (:password (get users {:id 1})))))
    (testing "A field the entity declares and the writes do not is read-only"
      (is (= '{e "ann@x"} (pull '{:admin {:users {{:id 1} {:email ?e}}}})))
      (is (= :schema-violation
             (-> (pull '{:admin {:users {[{:id 1} {:email "x"}] ?_}}}) :errors first :code))))
    (testing "Each role reads its own fields of the same entity"
      (is (= '{m [{:id 1 :name "Ann"}] a [{:id 1 :name "Ann" :email "ann@x"}]}
             (pull '{:member {:users ?m} :admin {:users ?a}}))))))

(deftest map-key-schema-takes-reads-only-test
  (let [items (coll/collection (coll/atom-source {:initial [{:id 1}]}))
        post  [:map [:id :int]]
        pull  (fn [k ptn]
                (remote/execute (constantly {:data   {:items items}
                                             :schema (pm/schema [:map [:items [:or [:vector post] [:map-of k post]]]])})
                                ptn))]
    (is (= '{i {:id 1}} (pull :map '{:items {{:id 1} ?i}})))
    (is (= [:schema-violation] (map :code (:errors (pull :map '{:items {[{:id 1} nil] ?_}})))))
    (is (= 1 (count items)))
    (testing ":any takes any key, a write included"
      (is (= '{ok true} (pull :any '{:items {[{:id 1} nil] ?ok}}))))))

(deftest recursive-sequence-next-to-a-write-test
  (let [items  (coll/collection (coll/atom-source))
        schema (pm/schema [:map
                           [:items [:map-of [:tuple :nil [:map [:n :int]]] [:map [:id :int]]]]
                           [:html [:schema {:registry {::node [:catn [:tag :keyword] [:children [:* [:schema [:ref ::node]]]]]}}
                                   [:ref ::node]]]])]
    (is (= '{id 1 html [:a [:b]]}
           (remote/execute (constantly {:data {:items items :html [:a [:b]]} :schema schema})
                           '{:items {[nil {:n 1}] {:id ?id}} :html ?html})))))

(deftest scan-lists-what-runs-test
  (let [by-id    [:map {:closed true} [:id :int]]
        input    [:map {:closed true} [:title :string]]
        post     [:map [:id :int] [:title :string]]
        n        [:map [:n :int]]
        custom   {:registry (merge (m/default-schemas)
                                   {:app/id    (m/-simple-schema {:type :app/id :pred int?})
                                    :app/query (m/-simple-schema {:type :app/query :pred :id})})}
        requests '{:list   ?r
                   :read   {{:id 1} ?r}
                   :create {[nil {:title "B"}] ?r}
                   :update {[{:id 1} {:title "B"}] ?r}
                   :delete {[{:id 1} nil] ?r}}
        ;; the path of the collection, its data and a pattern around `request`
        places   {[:posts]         [(fn [posts] {:posts posts}) (fn [request] {:posts request})]
                  [:org :posts]    [(fn [posts] {:org {:type :a :posts posts}}) (fn [request] {:org {:posts request}})]
                  [:orgs :* :posts] [(fn [posts] {:orgs [{:posts posts}]}) (fn [request] {:orgs [{:posts request}]})]
                  [:by-id :* :posts] [(fn [posts] {:by-id {{:id 9} {:posts posts}}}) (fn [request] {:by-id {{:id 9} {:posts request}}})]}
        runs?    (fn [schema [data pattern] op request]
                   (let [rows   [{:id 1 :title "A"}]
                         items  (coll/collection (coll/atom-source {:initial rows}))
                         result (remote/execute (constantly {:data (data items) :schema (pm/schema schema)}) (pattern request))]
                     (case op
                       :list (= rows (some->> (get result 'r) (map #(into {} %))))
                       :read (= (first rows) (get result 'r))
                       (not= rows (map #(into {} %) items)))))]
    (doseq [[path schema]
            (concat
             (for [keys [by-id
                         [:map [:id :int]]
                         :any
                         [:vector :any]
                         [:fn coll?]
                         [:tuple :nil input]
                         [:tuple by-id input]
                         [:tuple by-id :nil]
                         [:tuple by-id [:maybe input]]
                         [:tuple [:maybe by-id] input]
                         [:tuple :any :any]
                         [:vector [:map [:id {:optional true} :int] [:title {:optional true} :string]]]
                         [:and [:or by-id [:tuple by-id :nil]] [:tuple :any :any]]
                         [:or by-id [:tuple :nil input] [:tuple by-id :nil]]]]
               [[:posts] [:map [:posts [:or [:vector post] [:map-of keys post]]]]])
             (for [posts [[:map-of by-id post] :any :map [:fn some?] [:or :map [:map-of by-id post]] [:and :any [:fn some?]]
                         [:and [:map-of by-id post] [:map-of :any post]]
                         [:and [:map-of [:or by-id [:tuple by-id :nil]] post] [:map-of [:tuple :any :any] post]]
                         [:and [:or [:vector post] [:map-of by-id post]] 'vector?]
                         [:and [:or [:vector post] [:map-of by-id post]] [:vector :any]]
                         [:and [:map-of [:tuple by-id :nil] post] n]
                         [:and [:or n [:vector post]] [:map-of :any post]]
                         [:and [:maybe n] [:map-of :any post]]
                         [:or [:and n [:map-of by-id post]] [:vector post]]
                         (m/schema [:map-of [:tuple :app/query :nil] [:map [:id :app/id]]] custom)]]
               [[:posts] [:map [:posts posts]]])
             (let [posts [:map [:type {:optional true} :keyword] [:posts [:map-of :any post]]]]
               [[[:org :posts] [:map [:org posts]]]
                [[:org :posts] [:map [:org [:multi {:dispatch :type} [:a posts]]]]]
                [[:org :posts] [:map [:org [:multi {:dispatch #(:type %)} [:a posts]]]]]
                [[:orgs :* :posts] [:map [:orgs [:vector posts]]]]
                [[:by-id :* :posts] [:map [:by-id [:map-of by-id posts]]]]]))]
      (testing (pr-str schema)
        (is (= (set (for [[op request] requests :when (runs? schema (places path) op request)] op))
               (get-in (rm/scan (pm/schema schema)) [:allowed path])))))))

(deftest missing-param-runs-nothing-test
  (let [items (coll/collection (coll/atom-source {:initial [{:id 1}]}))]
    (is (= {:errors [{:code :invalid-pattern :reason "No value for $name"}]}
           (remote/execute (constantly {:data {:items items}}) '{:items {[nil {:name $name}] ?_}} {:params {:nam "A"}})))
    (is (= 1 (count items)))))

(deftest read-failure-without-errors-config-422-test
  (testing "Read failure without :errors config returns 422 (generic match-failure)"
    (let [api (fn [_req] {:data {:broken nil}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:broken {:deep ?v}}))]
      (is (= 422 (:status resp))))))

;;--- mutation errors ---

(deftest mutation-success-200-test
  (testing "Successful mutation returns 200 with created entity"
    (let [resp (test-handler (pull-request '{:guarded {:items {[nil {:name "Carol"}] ?c}}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (= "Carol" (:name (get body 'c))) "Created entity returned"))))

(deftest mutation-error-detected-403-test
  (testing "Mutation error from wrap-mutable returns 403"
    (let [resp (test-handler (pull-request '{:guarded {:items {[{:id 1} {:name "Bob"}] ?r}}}))
          body (decode-body resp)]
      (is (= 403 (:status resp)))
      (is (= :forbidden (get-in body [:errors 0 :code]))))))

(deftest mutation-role-gated-forbidden-test
  (testing "Mutation through role-gated error map returns 403 (forbidden detected before collection)"
    (let [resp (test-handler (pull-request '{:private {:items {[nil {:name "X"}] ?r}}}))]
      (is (= 403 (:status resp))))))

;;--- exceptions ---

(deftest mutation-exception-500-test
  (testing "Exception during mutation returns 500"
    (let [throwing-coll (coll/wrap-mutable (coll/collection (coll/atom-source))
                                           (fn [_ _ _] (throw (ex-info "DB connection lost" {}))))
          api (fn [_req] {:data {:items throwing-coll}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:items {[nil {:name "X"}] ?r}}))]
      (is (= 500 (:status resp))))))

(deftest read-exception-500-test
  (testing "Exception from api-fn on read returns 500"
    (let [api (fn [_req] (throw (ex-info "Service unavailable" {})))
          handler (http/make-handler api)
          resp (handler (pull-request '{:x ?x}))]
      (is (= 500 (:status resp))))))

(deftest mutation-exception-from-api-fn-500-test
  (testing "Exception from api-fn on mutation returns 500"
    (let [api (fn [_req] (throw (ex-info "Service unavailable" {})))
          handler (http/make-handler api)
          resp (handler (pull-request '{:x {[nil {:a 1}] ?r}}))]
      (is (= 500 (:status resp))))))

;;--- ILookup error detection ---

(deftest read-ilookup-error-partial-success-test
  (testing "Error inside ILookup detected, sibling succeeds → 200 partial"
    (let [api (fn [_req]
                {:data   {:ok  (coll/lookup {:name (delay "Alice")})
                          :err (coll/lookup {:name (delay (coll/error :forbidden "No access"))})}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:ok {:name ?n} :err {:name ?e}}))
          body (decode-body resp)]
      (is (= 200 (:status resp)))
      (is (= "Alice" (get body 'n)))
      (is (= :forbidden (get-in body [:errors 0 :code])))
      (is (= [:err :name] (get-in body [:errors 0 :path]))))))

(deftest read-ilookup-all-error-test
  (testing "All ILookup paths error → 403"
    (let [api (fn [_req]
                {:data   (coll/lookup
                          {:a (delay (coll/error :forbidden "No"))
                           :b (delay (coll/error :forbidden "No"))})
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:a ?x :b ?y}))]
      (is (= 403 (:status resp))))))

(deftest read-ilookup-intermediate-error-test
  (testing "Error at intermediate ILookup node → 403"
    (let [api (fn [_req]
                {:data   {:role (coll/lookup
                                 {:resource (coll/error :forbidden "No access")})}
                 :errors {:codes {:forbidden 403}}})
          handler (http/make-handler api)
          resp (handler (pull-request '{:role {:resource {:name ?n}}}))]
      (is (= 403 (:status resp))))))

(deftest client-handlers-test
  (let [at      (java.time.Instant/ofEpochMilli 0)
        h       {'time/instant {:type  java.time.Instant
                                :write str
                                :read  #(java.time.Instant/parse %)}}
        handler (remote/make-handler (fn [_] {:data {:at at} :schema {:at :any}})
                                     {:formats [(format/transit-json {:handlers h :strict? false})]})
        jetty   (jetty/run-jetty handler {:port 0 :join? false})
        url     (str "http://localhost:" (.getPort (.getURI jetty)) "/api")]
    (try
      (testing "the client reads a server's handled types with the same handlers"
        (is (= {'at at} ((client/connect url {:handlers h}) '{:at ?at}))))
      (testing "and without them, refuses the tag"
        (is (thrown-with-msg? Exception #"No handler for tag time/instant"
                              ((client/connect url) '{:at ?at}))))
      (testing "schema returns the schema the server serves"
        (is (= {:schema {:at :any}} (client/schema (client/connect url)))))
      (finally (.stop jetty)))))

