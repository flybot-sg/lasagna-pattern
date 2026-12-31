(ns sg.flybot.lasagna.remote.http-test
  "Tests for HTTP transport implementation"
  (:require [sg.flybot.lasagna.testing :refer [like? thrown]]
            [sg.flybot.lasagna.pattern.sandbox :as sandbox]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [ring.adapter.jetty :as jetty]
            [sg.flybot.lasagna.collection :as coll]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.remote :as remote]
            [sg.flybot.lasagna.remote.client :as client]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.http :as http :refer
             [decode default-ex->error encode execute make-handler]]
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

(defn- test-crashing-api-fn [_ctx] (throw (ex-info "Service unavailable" {})))

(deftest decode-test
  ;; encode/decode with handlers, or with a Format
  (let [date-handlers {'time/date {:type java.time.LocalDate
                                   :write str
                                   :read #(java.time.LocalDate/parse %)}}]
    (is (= (decode (encode {:at (java.time.LocalDate/of 2026 12 3)}
                           :transit-json
                           {:handlers date-handlers})
                   :transit-json
                   {:handlers date-handlers})
           {:at (java.time.LocalDate/of 2026 12 3)}))
    (is (= {:a 1} (decode (encode {:a 1} (format/edn)) (format/edn))))))

(deftest missing-param-test
  ;; in a key, in a value; a nil param is named, and $ alone is no param
  (is (= '[$q $b nil]
         (map #(#'http/missing-param % {:v nil})
           '[{:a {[$q $v] ?r}} {:a $b} {:a $v :b $}]))))

(deftest print-ex->error-test
  ;; prints an exception, not a refusal
  (is
    (=
      [[:execution-error
        "remote: exception, give :ex->error to log it - boom\n"]
       [:execution-error
        "remote: exception, give :ex->error to log it - java.lang.NullPointerException\n"]
       [:invalid-query ""]]
      (for [e [(ex-info "boom" {}) (NullPointerException.)
               (ex-info "No index" (coll/error :invalid-query "No index"))]
            :let [out (java.io.StringWriter.)]]
        [(:code (binding [*err* out] (#'http/print-ex->error e nil)))
         (str out)]))))

(deftest response->http-status-test
  ;; an error the library returns has a status
  (is (= [403 422]
         (map #(#'http/response->http-status {:errors [{:code %}]})
           [:forbidden :invalid-mutation]))))

(deftest misplaced-write-test
  ;; only a lone write key in maps nested from the root is in place
  (is (= [nil [nil {:x 1}] [nil {:x 1}] [nil {:y 1}] [nil {:x 1}]]
         (map #'http/misplaced-write
           ['{:a {[nil {:x 1}] ?r} :b ?b} '{:a {[nil {:x 1}] ?r :b ?b}}
            '{:a (? :or {[nil {:x 1}] ?r})}
            '{:a {[nil {:x 1}] {[nil {:y 1}] ?r}}}
            '{:a (? :map [nil {:x 1}] ?r)}]))))

(deftest read-backs-test
  ;; the path of each write key, through keys that are not writes
  (is (= '{[:a [nil {:x 1}]] ?r [:b {:id 1} [{:id 1} nil]] ?d}
         (into
           {}
           (#'http/read-backs
            '{:a {[nil {:x 1}] ?r} :b {{:id 1} {[{:id 1} nil] ?d}} :c ?c})))))

(deftest branch-by-value?-test
  ;; at the root, on the way, or in a union on the way; not below the write,
  ;; nor for a key that the map itself declares
  (is
    (= [true true true true false false false]
       (let [items (fn [post] [:or [:vector post] [:map-of :any post]])
             tagged [:multi {:dispatch :type} [:a [:map [:items (items :any)]]]]
             path [:org :items [nil {}]]]
         (map (fn [[s path]] (#'http/branch-by-value? (pm/schema s) path))
           [[[:multi {:dispatch :type} [:a [:map [:org :any]]]] path]
            [[:map [:org tagged]] path]
            [[:map [:org [:or :string tagged]]] path]
            [[:or :string [:map [:org tagged]]] path]
            [[:map [:org [:map [:items (items tagged)]]]] path]
            [[:map
              [:org [:map [:items (items :any)] [:malli.core/default tagged]]]]
             path] [:any path]])))))

(deftest compile-opts-test
  ;; the caller's :resolve and :eval-fn replace the sandbox's
  (is (= {:resolve :r :eval-fn :e}
         (select-keys (#'http/compile-opts {:resolve :r :eval-fn :e} nil 1)
                      [:resolve :eval-fn])))
  (is (= 250000 (:max-steps (#'http/compile-opts nil nil 4)))))

(deftest execute-test
  ;; the sandbox refuses a predicate off its list, and a deep pattern
  (is (= [{:code :invalid-pattern
           :reason "Predicate not allowed in sandboxed patterns"}
          {:code :invalid-pattern :reason "Pattern too deeply nested"}]
         (let [api (fn [_] {:data {:xs [1 2]}})]
           (map #(-> (execute api %)
                     :errors
                     first)
             ['{:xs (?x :when slurp)}
              (reduce (fn [p _] {:a p}) '?x (range 5000))]))))
  ;; and a match that takes too many steps
  (is (= {:errors [{:code :invalid-pattern
                    :reason "The match takes too many steps"}]}
         (with-redefs [sandbox/max-steps 100]
           (execute (fn [_] {:data {:xs (range 40)}}) '{:xs [?a* ?b* :end]}))))
  (let [denied (coll/error :forbidden "No")
        serving (fn serving [data] (constantly {:data data}))]
    ;; --- reads ---
    ;; a pattern that does not fit the schema is invalid, not forbidden
    (is (like? [{:code :invalid-pattern}]
               (:errors (execute (fn [_]
                                   {:data {:r {:name "A"}}
                                    :schema {:r {:name :string}}})
                                 '{:r [?x]}))))
    ;; a test of an error fails its path, under a schema too
    (is (= {:errors [{:code :forbidden :reason "No" :path [:role]}]}
           (execute (fn [_] {:data {:role denied} :schema {:role :keyword}})
                    '{:role :admin})))
    ;; an error at the root drops each variable under it, and has no path
    (is (= {:errors [{:code :forbidden :reason "No"}]}
           (execute (serving denied) '{:items ?all})))
    ;; --- writes: a [query value] key ---
    ;; the writes run first, so the reads see them
    (is (= '{all [{:id 1 :name "A"} {:id 2 :name "B"}] id 2}
           (let [items (coll/collection (coll/atom-source
                                          {:initial [{:id 1 :name "A"}]}))]
             (execute (serving {:all (coll/read-only items) :w items})
                      '{:all ?all :w {[nil {:name "B"}] {:id ?id}}}))))
    ;; a refused write fails its path
    (is (= {:errors [{:code :forbidden :reason "No" :path [:items]}]}
           (execute (serving {:items (coll/wrap-mutable (coll/collection
                                                          (coll/atom-source))
                                                        (fn [_ _ _] denied))})
                    '{:items {[nil {:name "X"}] ?r}})))
    ;; a write under an error does not run, and reports the error
    (is (= [[{:code :forbidden :reason "No" :path [:private]}] 0]
           (let [items (coll/collection (coll/atom-source))]
             [(:errors (execute (serving {:private (assoc denied :items items)})
                                '{:private {:items {[nil {:name "X"}] ?r}}}))
              (count items)])))
    ;; a write and a test under the same error report it once
    (is (= {:errors [{:code :forbidden :reason "No" :path [:private]}]}
           (execute (serving {:private denied})
                    '{:private {:items {[nil {:name "X"}] ?r} :role :admin}})))
    ;; a write that throws fails its path only
    (is (= ['{n 1}
            [{:code :execution-error
              :reason "Internal server error"
              :path [:items]}]]
           (let [boom (coll/wrap-mutable (coll/collection (coll/atom-source))
                                         (fn [_ _ _]
                                           (throw (ex-info "disk full" {}))))
                 r (execute (serving {:items boom :n 1})
                            '{:items {[nil {:name "X"}] ?r} :n ?n})]
             [r (#'http/partial-errors r)])))
    ;; a read-back that does not match fails its path only: the write ran
    (is (= [{} [[:match-failure [:items :id]]] 1]
           (let [items (coll/collection (coll/atom-source))
                 r (execute (serving {:items items})
                            '{:items {[nil {:name "X"}]
                                        {:id (?i :when string?)}}})]
             [r (map (juxt :code :path) (#'http/partial-errors r))
              (count items)])))
    ;; a read that binds a variable a read-back bound differently fails
    (is (= ['{x "X"}
            [{:code :binding-conflict :reason "binding conflict for 'x'"}]]
           (let [r (execute (serving {:items (coll/collection
                                               (coll/atom-source))
                                      :n "Y"})
                            '{:n ?x :items {[nil {:name "X"}] {:name ?x}}})]
             [r (#'http/partial-errors r)])))
    ;; a read-back or a read that throws fails its path only: the writes ran
    (is (= ['{id 1}
            [{:code :execution-error :reason "Internal server error" :path [:w]}
             {:code :execution-error :reason "Internal server error"}]]
           (let [boom (coll/lookup {:x (delay (throw (ex-info "down" {})))})
                 r (execute (serving {:items (coll/collection
                                               (coll/atom-source))
                                      :w (coll/wrap-mutable (coll/lookup {})
                                                            (fn [_ _ _] boom))
                                      :boom boom})
                            '{:items {[nil {:name "X"}] {:id ?id}}
                              :w {[nil {:a 1}] {:x ?x}}
                              :boom {:x ?y}})]
             [r (#'http/partial-errors r)])))
    ;; as does a lazy value that throws once realized, or the path of a write
    (is (= ['{id 1}
            [["No index for query" [:posts {:slug "a"}]]
             ["Internal server error" nil]]]
           (let [boom (coll/lookup {:x (delay (throw (ex-info "down" {})))})
                 r (execute (serving
                              {:items (coll/collection (coll/atom-source))
                               :posts (coll/collection (coll/atom-source))
                               :boom boom})
                            '{:items {[nil {:name "X"}] {:id ?id}}
                              :posts {{:slug "a"} {[nil {:n 1}] ?w}}
                              :boom ?b})]
             [r (map (juxt :reason :path) (#'http/partial-errors r))])))
    ;; and an Error, which is no Exception
    (is (= ['{id 1} [:execution-error]]
           (let [r (execute (serving {:items (coll/collection
                                               (coll/atom-source))
                                      :me (coll/lookup
                                            {:x (delay (assert false "no"))})})
                            '{:items {[nil {:name "X"}] {:id ?id}} :me ?me})]
             [r (map :code (#'http/partial-errors r))])))
    ;; a write key not alone in its map runs nothing
    (is (= [[{:code :invalid-pattern
              :reason
                "A write must be the only key of a map nested from the root"}]
            {:id 1}]
           (let [items (coll/collection (coll/atom-source {:initial [{:id
                                                                        1}]}))]
             [(:errors (execute (serving {:items items})
                                '{:items {{:id 1} ?old [{:id 1} {:n 2}] ?new}}))
              (get items {:id 1})])))
    ;; nor does a pattern that does not compile, wherever it is
    (is (= [#{[:invalid-pattern]} 0]
           (let [items (coll/collection (coll/atom-source))]
             [(set (for [bad '[?r* (?r* :take "a") (?r? :take 1) [(?_ :skip -1)]
                               {:id (? :term)} {:id (? :-> (? :any) (? :term))}
                               (? :-> (? :one ?x) (? :any)) (? :val 1 2)
                               (? or 1 2)]
                         pattern [{:items {[nil {:name "X"}] bad}}
                                  {:items {[nil {:name "X"}] '?r} :n bad}]]
                     (map :code
                       (:errors (execute (serving {:items items :n 1})
                                         pattern))))) (count items)])))
    ;; a part the schema refuses runs nothing
    (is (like? [[{:code :schema-violation}] 0]
               (let [items (coll/collection (coll/atom-source))]
                 [(:errors (execute (fn [_]
                                      {:data {:items items}
                                       :schema {:items :any}})
                                    '{:items {[nil {:name "X"}] ?r} :other ?o}))
                  (count items)])))
    ;; as does a lookup or a write by a field that the key schema does not list, right or wrong
    (is (= [#{[:schema-violation]} 1]
           (let [items (coll/collection (coll/atom-source
                                          {:initial [{:id 1 :pw "s"}]}))
                 by-id [:map [:id :int]]
                 schema (pm/schema [:map
                                    [:items
                                     [:map-of [:or by-id [:tuple by-id :nil]]
                                      by-id]]])]
             [(set (for [pw ["s" "x"]
                         k [{:id 1 :pw pw} [{:id 1 :pw pw} nil]]]
                     (map :code
                       (:errors (execute (constantly {:data {:items items}
                                                      :schema schema})
                                         {:items {k '?r}}))))) (count items)])))
    ;; a create with such a field runs only when the schema of the item hides nothing
    (is (= [[[:schema-violation] []] [[] [{:id 1 :title "b" :extra 1}]]]
           (for [item [[:map [:title :string]] :any]
                 :let [items (coll/collection (coll/atom-source))
                       schema (pm/schema [:map
                                          [:items
                                           [:map-of
                                            [:tuple :nil
                                             [:map [:title :string]]] item]]])]]
             [(map :code
                (:errors (execute (constantly {:data {:items items}
                                               :schema schema})
                                  '{:items {[nil {:title "b" :extra 1}] ?r}})))
              (coll/realize items)])))
    ;; as does a write under a schema that picks its branch from the value
    (is (like? [[{:code :invalid-pattern :path [:org :items]}] 0]
               (let [items (coll/collection (coll/atom-source))
                     org [:multi {:dispatch :type}
                          [:a [:map [:items [:map-of :any :any]]]]
                          [:b [:map [:n :int]]]]]
                 [(:errors (execute (fn [_]
                                      {:data {:org {:type :b :items items}}
                                       :schema {:org (pm/schema org)}})
                                    '{:org {:items {[nil {:name "X"}] ?r}}}))
                  (count items)])))
    ;; a Malli schema without pm/schema fails every request, and no write runs
    (let [shown {:ex->error (fn [e _]
                              {:code :execution-error :reason (ex-message e)})}]
      (is (= [#{[:execution-error true]} [{:id 1}]]
             (let [items (coll/collection (coll/atom-source {:initial [{:id
                                                                          1}]}))
                   raw [:or [:vector :any]
                        [:map-of [:tuple :nil [:map [:n :int]]] :any]]]
               [(set (for [schema [{:items raw} [:map [:items raw]]
                                   (m/schema [:map [:items raw]])]
                           pattern '[{:items {[{:id 1} nil] ?r}}
                                     {:items {[nil {:n "x"}] ?r}} {:items ?all}]
                           {:keys [code reason]}
                             (:errors (execute (constantly {:data {:items items}
                                                            :schema schema})
                                               pattern
                                               shown))]
                       [code (boolean (re-find #"pm/schema" reason))]))
                (coll/realize items)])))
      ;; so does a :schema without a value. No :schema key checks nothing
      (is (like? [[[{:code :execution-error :reason #":schema has no value"}]
                   [{:code :execution-error}]] 1 '{r true}]
                 (let [items (coll/collection (coll/atom-source {:initial
                                                                   [{:id 1}]}))]
                   [(for [schema [nil false]]
                      (:errors (execute (constantly {:data {:items items}
                                                     :schema schema})
                                        '{:items {[{:id 1} nil] ?r}}
                                        shown))) (count items)
                    (execute (constantly {:data {:items items}})
                             '{:items {[{:id 1} nil] ?r}})])))
      ;; as does an unknown key in :errors
      (is (= [[{:code :execution-error
                :reason ":errors takes only :codes, got (:detect)"}] 0]
             (let [items (coll/collection (coll/atom-source))]
               [(:errors (execute (constantly {:data {:items items}
                                               :errors {:detect :error}})
                                  '{:items {[nil {:name "X"}] ?r}}
                                  shown)) (count items)])))
      ;; --- :ex->error hook ---
      ;; the hook gets the throwable and {:pattern :context}, and what it
      ;; returns is the wire error
      (is (= [[{:code :unavailable :reason "Service unavailable"}]
              {:pattern '{:x ?x} :context {:req 1}}]
             (let [seen (atom nil)
                   res (execute test-crashing-api-fn
                                '{:x ?x}
                                {:context {:req 1}
                                 :ex->error (fn [e hctx]
                                              (reset! seen hctx)
                                              {:code :unavailable
                                               :reason (ex-message e)})})]
               [(:errors res) @seen]))))))

(deftest named-params?-test
  (is (= [true true true false false]
         (map #'http/named-params? [nil {:a 1} {"a" 1} [:a 1] {1 2}]))))

(deftest make-handler-test
  ;; make-handler threads :ex->error; :context in hook is the ring request
  (is (= [500 "Service unavailable" "/api"]
         (let [seen (atom nil)
               handler (make-handler test-crashing-api-fn
                                     {:ex->error (fn [e hctx]
                                                   (reset! seen [e hctx])
                                                   (default-ex->error e))})
               resp (handler {:request-method :post
                              :uri "/api"
                              :headers {"content-type" "application/edn"
                                        "accept" "application/edn"}
                              :body (encode {:pattern '{:x ?x}} :edn)})
               [e hctx] @seen]
           [(:status resp) (ex-message e) (:uri (:context hctx))])))
  ;; a response a format cannot encode: an :encode-error with the reason of the hook
  (is (= [[500 [{:code :encode-error :reason "Internal server error"}]]
          [500
           [{:code :encode-error
             :reason ["No handler for java.time.LocalDate" '{:at ?at}]}]]]
         (for
           [hook [nil
                  (fn [e hctx]
                    {:code :x :reason [(ex-message e) (:pattern hctx)]})]
            :let [api (fn [_] {:data {:at (java.time.LocalDate/of 2026 12 3)}})
                  handler
                    (make-handler api {:formats [(format/edn)] :ex->error hook})
                  resp (handler {:request-method :post
                                 :uri "/api"
                                 :headers {"content-type" "application/edn"}
                                 :body (encode {:pattern '{:at ?at}} :edn)})]]
           [(:status resp) (:errors (decode (:body resp) :edn))])))
  ;; 200 when a write ran: a 500 would tell the client to send it again
  (is
    (= [200 :encode-error]
       (let [api (fn [_]
                   {:data {:items (coll/collection (coll/atom-source))
                           :at (java.time.LocalDate/of 2026 12 3)}})
             handler (make-handler api {:formats [(format/edn)]})
             resp (handler {:request-method :post
                            :uri "/api"
                            :headers {"content-type" "application/edn"}
                            :body (encode {:pattern '{:items {[nil {:name "X"}]
                                                                {:id ?id}}
                                                      :at ?at}}
                                          :edn)})]
         [(:status resp)
          (-> (decode (:body resp) :edn)
              :errors
              first
              :code)])))
  ;; :formats must have one
  (is (like? #:error{:message #"at least one format"}
             (thrown (fn [] (make-handler (fn [_] {}) {:formats []})))))
  ;; also for the schema
  (is (= [500
          {:errors [{:code :execution-error :reason "Internal server error"}]}
          ["Service unavailable" "/api/_schema"]]
         (let [seen (atom nil)
               resp ((make-handler test-crashing-api-fn
                                   {:ex->error (fn [e hctx]
                                                 (reset! seen [(ex-message e)
                                                               (:uri (:context
                                                                       hctx))])
                                                 (default-ex->error e))})
                      {:request-method :get
                       :uri "/api/_schema"
                       :headers {"accept" "application/edn"}})]
           [(:status resp) (decode (:body resp) :edn) @seen])))
  ;; throwing hook escapes the handler, not mislabeled :decode-error 400
  (is (like? #:error{:message "hook bug"}
             (thrown (fn []
                       (let [handler (make-handler
                                       test-crashing-api-fn
                                       {:ex->error (fn [_ _]
                                                     (throw (ex-info "hook bug"
                                                                     {})))})]
                         (handler {:request-method :post
                                   :uri "/api"
                                   :headers {"content-type" "application/edn"}
                                   :body (encode {:pattern '{:x ?x}}
                                                 :edn)}))))))
  ;; a malformed body, one nested too deep, and params that are no map
  (is (= [[400 :decode-error] [400 :decode-error] [400 :invalid-request]]
         (let [handler (make-handler test-crashing-api-fn {})]
           (for [body ["{unbalanced" (apply str (repeat 20000 "["))
                       "{:pattern {:a $a} :params [1]}"]
                 :let [resp (handler {:request-method :post
                                      :uri "/api"
                                      :headers {"content-type" "application/edn"
                                                "accept" "application/edn"}
                                      :body (.getBytes body)})]]
             [(:status resp)
              (-> (decode (:body resp) :edn)
                  :errors
                  first
                  :code)])))))

