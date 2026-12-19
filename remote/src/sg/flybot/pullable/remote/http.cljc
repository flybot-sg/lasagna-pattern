(ns ^:no-doc sg.flybot.pullable.remote.http
  "HTTP transport implementation for pull protocol.

   Internal namespace - use sg.flybot.pullable.remote for public API."
  (:require
   [clojure.walk]
   [sg.flybot.pullable.impl :as pattern]
   [sg.flybot.pullable.sandbox :as sandbox]
   [sg.flybot.pullable.collection :as coll]
   [sg.flybot.pullable.remote.format :as format]
   #?(:clj [clojure.java.io :as io]))
  #?(:cljs (:require-macros [sg.flybot.pullable.remote.http :refer [direct-satisfies?]]))
  #?(:clj (:import [java.io ByteArrayInputStream])))

;;=============================================================================
;; Protocol Utilities
;;=============================================================================

#?(:clj
   (defmacro ^:private direct-satisfies?
     "Fast path for `satisfies?`. Macro — CLJS's `satisfies?` needs the
   protocol as a compile-time symbol, which a function wrapper would lose."
     [protocol-sym v]
     (if (:ns &env)
       `(cljs.core/satisfies? ~protocol-sym ~v)
       `(let [v#        ~v
              protocol# ~protocol-sym
              impls#    (:impls protocol#)
              cls#      (class v#)]
          (or (instance? (:on-interface protocol#) v#)
              (contains? impls# cls#)
              (boolean (some impls# (supers cls#))))))))

;;=============================================================================
;; Content Types & Negotiation
;;=============================================================================

(def default-formats
  "The formats a handler speaks unless given `:formats`: those of
   `remote.format/formats`, transit+json first, not strict (a value with no
   handler is left to the format, e.g. a record goes as a map)."
  (format/formats {:strict? false}))

(def content-types
  "Format keyword -> media type, for `default-formats`."
  (into {} (map (juxt format/id format/media-type)) default-formats))

(defn- parse-content-type
  "The format of `fs` named by a Content-Type header, or nil."
  [fs content-type]
  (format/by-media-type fs content-type))

(defn- negotiate-format
  "The format of `fs` an Accept header asks for; the first when it asks for
   none of them."
  [fs accept-header]
  (or (format/negotiate fs accept-header) (first fs)))

;;=============================================================================
;; Encoding
;;=============================================================================

(defn format-of
  "`fmt` when it is a `remote.format/Format`; when it is a keyword
   (:transit-json, :edn, or on the JVM :transit-msgpack), that default
   format, not strict, with `handlers`."
  ([fmt] (format-of fmt nil))
  ([fmt handlers]
   (if-not (keyword? fmt)
     fmt
     (or (some #(when (= fmt (format/id %)) %)
               (if (seq handlers)
                 (format/formats {:handlers handlers :strict? false})
                 default-formats))
         (throw (ex-info (str "Unknown format " fmt) {:format fmt}))))))

(defn encode
  "Encode value to bytes. `fmt`: a `remote.format/Format`, or a keyword
   for one of `default-formats` (see `format-of`). Options: `:handlers`,
   with a keyword."
  ([value fmt] (encode value fmt {}))
  ([value fmt {:keys [handlers]}]
   (format/encode-bytes (format-of fmt handlers) value)))

(defn decode
  "Decode bytes (on the JVM, or a ByteArrayInputStream) to Clojure data.
   `fmt` and options as for `encode`."
  ([input fmt] (decode input fmt {}))
  ([input fmt {:keys [handlers]}]
   (format/decode-bytes (format-of fmt handlers)
                        #?(:clj  (if (instance? ByteArrayInputStream input)
                                   (.readAllBytes ^ByteArrayInputStream input)
                                   input)
                           :cljs input))))

^:rct/test
(comment
  ;; encode/decode with handlers, or with a Format
  (def date-handlers {'time/date {:type  java.time.LocalDate
                                  :write str
                                  :read  #(java.time.LocalDate/parse %)}})
  (= {:at (java.time.LocalDate/of 2026 12 3)}
     (decode (encode {:at (java.time.LocalDate/of 2026 12 3)} :transit-json {:handlers date-handlers})
             :transit-json {:handlers date-handlers}))
  ;=> true
  (decode (encode {:a 1} (format/edn)) (format/edn)) ;=> {:a 1}
  )

;;=============================================================================
;; Pattern Parameterization
;;=============================================================================

(defn- param-rule
  "Create a rule that substitutes a $-prefixed symbol with a value.
   Follows rule protocol: returns value on match, nil otherwise."
  [param-sym value]
  (fn [data]
    (when (= data param-sym)
      value)))

(defn- params->rules
  "Convert params map to substitution rules.
   {:id \"123\"} -> rule replacing '$id with \"123\""
  [params]
  (map (fn [[k v]]
         (param-rule (symbol (str "$" (name k))) v))
       params))

(defn- resolve-params
  "Apply parameter substitution to pattern using rule system."
  [pattern params]
  (if (seq params)
    (pattern/apply-rules (params->rules params) pattern)
    pattern))

^:rct/test
(comment
  ;; param-rule: matches exact symbol
  ((param-rule '$id "123") '$id) ;=> "123"
  ;; param-rule: returns nil on no match
  ((param-rule '$id "123") '$other) ;=> nil

  ;; resolve-params: substitutes $-prefixed symbols
  (resolve-params '{:user {:id $id :name ?name}} {:id "user-123"})
  ;=> '{:user {:id "user-123" :name ?name}}

  ;; resolve-params: empty params returns pattern unchanged
  (resolve-params '{:user {:id $id}} {})
  ;=> '{:user {:id $id}}
  )

;;=============================================================================
;; Response Helpers
;;=============================================================================

(defn- normalize-value
  "Normalize a value for serialization.
   Types implementing Wireable are converted via ->wire.
   Standard Clojure data passes through unchanged."
  [x]
  (clojure.walk/postwalk
   (fn [v]
     (if (direct-satisfies? coll/Wireable v)
       (coll/->wire v)
       v))
   x))

(defn- success
  "Build success response containing only the vars bindings.
   The response IS the vars map directly - no wrapper."
  [_data vars]
  (normalize-value vars))

(defn- error [code reason & [path]]
  (cond-> {:code code :reason reason}
    path (assoc :path path)))

(defn- failure [err]
  {:errors (if (sequential? err) err [err])})

(defn default-ex->error
  "Exception → {:code :execution-error :reason <message>}.
   Default for :ex->error; compose with it to log then delegate."
  ([e] (default-ex->error e nil))
  ([e _]
   (error :execution-error
          #?(:clj (.getMessage ^Exception e) :cljs (.-message e)))))

^:rct/test
(comment
  ;; default conversion, exposed for composition
  (default-ex->error (ex-info "boom" {}))
  ;=> {:code :execution-error :reason "boom"}
  )

(defn- success? [response]
  (not (contains? response :errors)))

(def ^:private protocol-error-codes
  "HTTP status codes for protocol-level errors (not app-specific)."
  {:invalid-request    400
   :decode-error       400
   :encode-error       500
   :schema-violation   403
   :invalid-pattern    422
   :binding-conflict   422
   :match-failure      422
   :not-found          404
   :method-not-allowed 405
   :execution-error    500})

^:rct/test
(comment
  ;; Protocol error codes
  (get protocol-error-codes :invalid-request) ;=> 400
  )

(defn- response->http-status
  "Determine HTTP status code from response.
   Success returns 200, errors return code based on error type.
   Uses protocol-error-codes merged with app-provided error-codes."
  ([response] (response->http-status response nil))
  ([response error-codes]
   (if (success? response)
     200
     (let [code (get-in response [:errors 0 :code])
           all-codes (merge protocol-error-codes error-codes)]
       (get all-codes code 500)))))

^:rct/test
(comment
  ;; response->http-status with custom codes
  (response->http-status {:errors [{:code :custom}]} {:custom 418})
  ;=> 418
  (response->http-status {:errors [{:code :unknown}]} nil) ;=> 500
  )

(defn- match-failure->error
  "Convert pattern MatchFailure to response error."
  [{:keys [reason matcher-type path value]}]
  (cond-> {:code (case matcher-type
                   :schema  :schema-violation
                   :pattern :invalid-pattern
                   :bind    :binding-conflict
                   :match-failure)
           :reason reason}
    (seq path) (assoc :path path)
    value (assoc :value value)))

;;=============================================================================
;; Ring Handler Implementation
;;=============================================================================

(defn- read-body [body]
  #?(:clj
     (cond
       (nil? body) nil
       (bytes? body) body
       :else (with-open [in (io/input-stream body)]
               (.readAllBytes in)))
     :cljs body))

(defn- respond
  "The Ring response with `status` and `response` encoded in `fmt`. A
   response that does not encode (e.g. a value a strict format has no
   handler for) becomes an `:encode-error`, 500."
  [status response fmt]
  ;; Wireable conversion already happened in `success` via `normalize-value`
  ;; (and in `handle-schema` for schema responses). No need to re-walk here.
  (let [[status body]
        ;; recovered here: the client gets an error it can read, not a bare 500
        (try [status (format/encode-bytes fmt response)]
             (catch #?(:clj Exception :cljs :default) e
               [500 (format/encode-bytes fmt (failure (error :encode-error
                                                             (str "Failed to encode the response: " (ex-message e)))))]))]
    {:status  status
     :headers {"Content-Type" (format/media-type fmt)}
     :body    #?(:clj (ByteArrayInputStream. body) :cljs body)}))

(defn- make-detect-fn
  "Build detect function from :detect config.
   Keyword → (fn [v] (get v kw)), function → wrapped with error context, nil → nil.
   User-provided functions are wrapped so exceptions surface with a descriptive message.
   The detect function calls :detect on a map only, never on a collection
   object.

   Contract: detect-fn must return nil (no error) or a map with :type and
   optional :message. Non-map truthy returns (e.g. strings, keywords) will
   cause downstream errors in path-walking and error classification."
  [detect]
  (when detect
    (let [detect-fn (if (keyword? detect)
                      #(get % detect)
                      (fn [v]
                        (try
                          (detect v)
                          (catch #?(:clj Exception :cljs js/Error) e
                            (throw (ex-info (str "Error detection function failed: "
                                                 #?(:clj (.getMessage e) :cljs (.-message e)))
                                            {:detect detect}
                                            e))))))]
      (fn [v] (when (map? v) (detect-fn v))))))

^:rct/test
(comment
  ;; calls :detect on a map, never on a collection object
  (map (make-detect-fn :error) [{:error {:type :forbidden}} (coll/lookup {:error {:type :forbidden}})])
  ;=> [{:type :forbidden} nil]
  )

(defn- recording
  "(fn [v]) that returns what `detect-fn` returns for `v`, and adds each
   [v error] it flags to the volatile `met`, once per value."
  [detect-fn met]
  (fn [v]
    (when-let [err (detect-fn v)]
      (when-not (some #(identical? v (first %)) @met)
        (vswap! met conj [v err]))
      err)))

^:rct/test
(comment
  ;; records a flagged value once, and nothing it does not flag
  (let [met (volatile! [])
        f   (recording (make-detect-fn :error) met)
        e   {:error {:type :t}}]
    [(f e) (f e) (f {:a 1}) @met])
  ;=> [{:type :t} {:type :t} nil [[{:error {:type :t}} {:type :t}]]]
  )

(defn- errors-in
  "{path error} for each value of `met`, [value error] pairs, that `x` holds
   at a path of map keys and sequence positions, found by identity. Walks
   only maps and sequential collections, and not into a value of `met`."
  [met x]
  (when (seq met)
    (letfn [(walk [acc x path]
              (if-let [[_ err] (some #(when (identical? x (first %)) %) met)]
                (assoc acc path err)
                (cond
                  (map? x)        (reduce (fn [a [k v]] (walk a v (conj path k))) acc x)
                  (sequential? x) (reduce (fn [a [i v]] (walk a v (conj path i))) acc (map-indexed vector x))
                  :else           acc)))]
      (walk {} x []))))

^:rct/test
(comment
  ;; at map keys and sequence positions, not an equal value
  (let [e {:error {:type :t}}]
    (errors-in [[e {:type :t}]] {:a [{:b 1} e] :c {:d e} :f (into {} e)}))
  ;=> {[:a 1] {:type :t} [:c :d] {:type :t}}

  ;; not into a value of met
  (let [e {:error {:type :t}} outer {:error {:type :o} :in e}]
    (errors-in [[outer {:type :o}] [e {:type :t}]] {:a outer}))
  ;=> {[:a] {:type :o}}

  ;; not into a collection object
  (let [e {:error {:type :t}}]
    (errors-in [[e {:type :t}]] {:a (coll/lookup {:b e})}))
  ;=> {}

  ;; nothing met
  (errors-in [] {:a 1}) ;=> nil
  )

(defn- error-map->errors
  "Convert error-map {path error-data} into wire-format errors."
  [error-map]
  (when (seq error-map)
    (mapv (fn [[path err]]
            (cond-> {:code   (or (:type err) :unknown)
                     :reason (or (:message err) "Unknown error")}
              (seq path) (assoc :path path)))
          error-map)))

(defn- execute-read
  "Returns partial success when some variables resolve cleanly, or full
   failure when errors leave no variable."
  [api-fn ctx pattern opts]
  (let [{:keys [data schema errors]} (api-fn ctx)
        detect-fn (make-detect-fn (:detect errors))
        met       (volatile! [])
        compiled  (pattern/compile-pattern
                   pattern
                   (cond-> (assoc (select-keys opts [:resolve :eval-fn]) :lookup coll/lookup-key)
                     (not (:resolve opts)) (assoc :resolve sandbox/safe-resolve)
                     (not (:eval-fn opts)) (assoc :eval-fn sandbox/safe-eval)
                     schema (assoc :schema schema :trim false)
                     detect-fn (assoc :opaque (recording detect-fn met) :passthrough false)))
        result    (compiled (pattern/vmr data))]
    (-> (if (pattern/failure? result)
          (failure (match-failure->error result))
          (let [errs (error-map->errors (errors-in @met (:val result)))
                vars (into {} (remove #(seq (errors-in @met (val %)))) (:vars result))]
            (if (and (seq errs) (empty? vars))
              (failure errs)
              (cond-> (success (:val result) vars)
                schema (pattern/restrict-vars result)
                (seq errs) (vary-meta assoc ::detected-errors errs)))))
        (vary-meta assoc ::error-codes (:codes errors)))))

(defn execute
  "Execute a pull pattern against an api-fn. Returns vars map or {:errors [...]}.
   On partial success, detected errors are attached as ::detected-errors metadata.

   Used by both the Ring handler and direct callers (e.g., browser sandbox).

   api-fn:  (fn [context] {:data ... :schema ... :errors ...})
   pattern: Clojure data structure (EDN)
   opts:    {:params    {...}  ; $-param substitution
             :resolve   fn     ; symbol resolver (default: safe whitelist)
             :eval-fn   fn     ; form evaluator (default: blocked)
             :context   map    ; passed to api-fn (default: {})
             :ex->error fn}    ; (fn [throwable {:pattern p :context ctx}]) →
                               ; {:code _ :reason _}; default
                               ; `default-ex->error`; must not throw"
  ([api-fn pattern] (execute api-fn pattern {}))
  ([api-fn pattern opts]
   (let [ctx (or (:context opts) {})]
     (try
       (let [resolved (resolve-params pattern (:params opts))
             _        (sandbox/check-depth! resolved)]
         (execute-read api-fn ctx resolved opts))
       (catch #?(:clj Exception :cljs js/Error) e
         (failure ((or (:ex->error opts) default-ex->error)
                   e {:pattern pattern :context ctx})))))))

^:rct/test
(comment
  ;; Security: patterns are sandboxed (sg.flybot.pullable.sandbox) by default
  (let [api (fn [_] {:data {:xs [1 2]}})]
    [(execute api '{:xs (?x :when vector?)})
     (-> (execute api '{:xs (?x :when slurp)}) :errors first :reason)
     (-> (execute api (reduce (fn [p _] {:a p}) '?x (range 101))) :errors first :reason)])
  ;=>
  ['{x [1 2]}
   "Predicate not allowed in sandboxed patterns"
   "Pattern too deeply nested"]

  ;; Single api-fn exercises: reads, mutations, error detection, schema.
  ;; - :public  → read-only collection
  ;; - :guarded → wrap-mutable with ownership check (update returns :error)
  ;; - :private → role-gated error branch (like with-role returning {:error ...})
  ;; - :restricted → has schema (only :name key declared)

  (def test-api-fn
    (let [src (coll/atom-source {:initial [{:id 1 :name "Alice"} {:id 2 :name "Bob"}]})
          items (coll/collection src)
          guarded (coll/wrap-mutable items
                                     (fn [coll query value]
                                       (if (some? query)
                                         {:error {:type :forbidden :message "Not yours"}}
                                         (coll/mutate! coll query value))))]
      (fn [_ctx]
        {:data   {:public     {:items (coll/read-only items)}
                  :guarded    {:items guarded}
                  :private    {:error {:type :forbidden :message "Not authorized"}}
                  :restricted {:name "Alice" :secret "s3cret"}}
         :schema {:public :any
                  :guarded {:items [:map-of :any {:id :number :name :string}]}
                  :private :any
                  :restricted {:name :string}}
         :errors {:detect :error
                  :codes  {:forbidden 403}}})))

  ;; --- reads ---

  (:errors (execute test-api-fn '{:public {:items (?x :when string?)}}))
  ;=>> [{:code :match-failure}]

  (get (execute test-api-fn '{:public {:items {{:id $uid} ?u}}} {:params {:uid 1}}) 'u)
  ;=>> {:id 1 :name "Alice"}

  ;; a pattern that does not fit the schema is invalid, not forbidden
  (:errors (execute test-api-fn '{:restricted [?x]}))
  ;=>> [{:code :invalid-pattern}]

  ;; --- read: a variable is trimmed by the schema of the place that bound it ---

  (defn by-role [data]
    (fn [_ctx] {:data   data
                :schema {:member {:u {:name :string}} :admin {:u {:name :string :secret :string}}}
                :errors {:detect :error :codes {:forbidden 403}}}))

  (map #(execute (by-role {% {:u {:name "ann" :secret "pw"}}}) '(? :or {:member {:u ?u}} {:admin {:u ?u}}))
       [:member :admin])
  ;=> '[{u {:name "ann"}} {u {:name "ann" :secret "pw"}}]

  ;; a key the schema does not declare, in one alternative, is still a :schema-violation
  (:errors (execute (by-role {}) '(? :or {:member {:u ?u}} {:guest {:u ?u}})))
  ;=>> [{:code :schema-violation}]

  ;; --- read: error detection ---

  ;; partial success: good branch succeeds, error branch in metadata
  (let [r (execute test-api-fn '{:public {:items ?all} :private {:items ?secret}})]
    [(get r 'all) (::detected-errors (meta r))])
  ;=>> [vector? [{:code :forbidden :reason "Not authorized" :path [:private]}]]

  ;; --- read: an error wherever the pattern meets it ---

  (def denied {:error {:type :forbidden :message "No"}})
  (defn detecting [data] (fn [_ctx] {:data data :errors {:detect :error :codes {:forbidden 403}}}))

  ;; in a sequence, it fails its position only
  (let [r (execute (detecting {:cols [denied {:a 1}]}) '{:cols [{:a {:b ?x}} {:a ?y}]})]
    [r (::detected-errors (meta r))])
  ;=> ['{y 1} [{:code :forbidden :reason "No" :path [:cols 0]}]]

  ;; under :or, it fails the path of the alternative that meets it
  (execute (detecting {:admin denied :member {:posts [1]}})
           '(? :or {:admin {:posts ?all}} {:member {:posts ?all}}))
  ;=> {:errors [{:code :forbidden :reason "No" :path [:admin]}]}

  ;; in a variable's value that no matcher meets, it is data
  (execute (detecting {:r {:a denied}}) '{:r (?v :when map?)})
  ;=> {'v {:a {:error {:type :forbidden :message "No"}}}}

  ;; in a variable's value that a matcher meets, it drops the variable
  (execute (detecting {:r {:a denied}}) '{:r (? :var v {:a ?x})})
  ;=> {:errors [{:code :forbidden :reason "No" :path [:r :a]}]}

  ;; under a pattern nested past it, it fails its own path
  (execute (detecting {:r {:a denied}}) '{:r {:a {:b {:c ?x}}}})
  ;=> {:errors [{:code :forbidden :reason "No" :path [:r :a]}]}

  ;; under a key the pattern does not name, it is not reported
  (let [r (execute (detecting {:guest {:x 1} :member denied}) '{:guest ?g})]
    [r (::detected-errors (meta r))])
  ;=> ['{g {:x 1}} nil]

  ;; from a collection, read or write, in a sequence or under :or
  (let [c (coll/wrap-mutable (coll/lookup {{:id 1} denied}) (fn [_ _ _] denied))]
    (map #(-> (execute (detecting {:cols [c] :r c :c c}) %) :errors first :path)
         ['{:cols [{{:id 1} ?x}]}
          '{:r (? :or {{:id 1} {:a {:b ?x}}} {{:id 1} ?x})}
          '{:cols [{[{:id 1} nil] ?x}]}
          '{:c (? :or {[{:id 1} nil] {:a ?a}} {:other ?o})}]))
  ;=> [[:cols 0 {:id 1}] [:r {:id 1}] [:cols 0 [{:id 1} nil]] [:c [{:id 1} nil]]]

  ;; --- read: root-level error detection ---

  (def test-root-error-api-fn
    (fn [_ctx]
      {:data   {:error {:type :forbidden :message "Not authenticated"}}
       :errors {:detect :error :codes {:forbidden 403}}}))

  ;; root-level error → all paths fail, no :path in error (root)
  (:errors (execute test-root-error-api-fn '{:items ?all}))
  ;=>> [{:code :forbidden :reason "Not authenticated"}]

  ;; --- read: custom detect-fn ---

  (def test-custom-detect-api-fn
    (fn [_ctx]
      {:data   {:resource {:status :denied :reason "Access denied"}}
       :errors {:detect (fn [v] (when (and (map? v) (= :denied (:status v)))
                                  {:type :forbidden :message (:reason v)}))
                :codes  {:forbidden 403}}}))

  (:errors (execute test-custom-detect-api-fn '{:resource {:name ?n}}))
  ;=>> [{:code :forbidden :reason "Access denied" :path [:resource]}]

  ;; --- read: throwing detect-fn wraps with descriptive message ---

  (def test-throwing-detect-api-fn
    (fn [_ctx]
      {:data   {:items {:name "Alice"}}
       :errors {:detect (fn [_] (throw (ex-info "kaboom" {})))}}))

  (-> (execute test-throwing-detect-api-fn '{:items {:name ?n}})
      :errors first :reason)
  ;=>> #"Error detection function failed: kaboom"

  ;; --- read: without :errors config, error maps pass through as regular data ---

  (def test-no-detect-api-fn
    (fn [_ctx] {:data {:broken {:error {:type :forbidden}}}}))

  (execute test-no-detect-api-fn '{:broken ?x})
  ;=>> {'x {:error {:type :forbidden}}}

  ;; vector-leaf error path is detected; remaining vars survive
  (def test-vec-error-api-fn
    (fn [_ctx]
      {:data {:ok {:n 1}
              :denied {:error {:type :forbidden :message "NA"}}}
       :errors {:detect :error :codes {:forbidden 403}}}))

  (let [r (execute test-vec-error-api-fn '{:ok {:n ?n} :denied [?items*]})]
    [(get r 'n) (contains? r 'items) (::detected-errors (meta r))])
  ;=>> [1 false [{:code :forbidden :reason "NA" :path [:denied]}]]

  ;; --- writes: a [query value] key ---

  ;; create succeeds through guarded collection
  (get (execute test-api-fn '{:guarded {:items {[nil {:name "Carol"}] ?c}}}) 'c)
  ;=>> {:id 3 :name "Carol"}

  ;; update on guarded → :forbidden, found before the schema trims the error
  (:errors (execute test-api-fn '{:guarded {:items {[{:id 1} {:name "Bob"}] ?r}}}))
  ;=>>
  [{:code :forbidden :reason "Not yours" :path [:guarded :items [{:id 1} {:name "Bob"}]]}]

  ;; a read-back that binds nothing still reports the refusal
  (:errors (execute test-api-fn '{:guarded {:items {[{:id 1} nil] ?_}}}))
  ;=>> [{:code :forbidden :path [:guarded :items [{:id 1} nil]]}]

  ;; so does a read-back the refusal does not match, next to a read
  (let [r (execute test-api-fn '{:guarded {:items {[{:id 1} nil] {:id (?i :when number?)}}}
                                 :public  {:items {{:id 1} ?u}}})]
    [r (::detected-errors (meta r))])
  ;=>> [{'u {:id 1}} [{:code :forbidden :path [:guarded :items [{:id 1} nil]]}]]

  ;; and so does any other read-back
  (let [guarded (coll/wrap-mutable (coll/collection (coll/atom-source)) (fn [_ _ _] denied))]
    (map #(:errors (execute (detecting {:items guarded}) {:items {[{:id 1} {:name "B"}] %}}))
         ['?_ '{:id (?i :when number?)} true '{:owner {:name ?o}}]))
  ;=> (repeat 4 [{:code :forbidden :reason "No" :path [:items [{:id 1} {:name "B"}]]}])

  ;; write to a path the schema does not declare → :schema-violation
  (:errors (execute test-api-fn '{:missing {[nil {:id 1}] ?r}}))
  ;=>> [{:code :schema-violation}]

  ;; write through error map (role-gated) → :forbidden (detected before collection)
  (:errors (execute test-api-fn '{:private {:items {[nil {:name "X"}] ?r}}}))
  ;=>> [{:code :forbidden :reason "Not authorized" :path [:private]}]

  ;; a write under an error does not run
  (let [items (coll/collection (coll/atom-source))]
    [(:errors (execute (detecting {:private (assoc denied :items items)})
                       '{:private {:items {[nil {:name "X"}] ?r}}}))
     (count items)])
  ;=> [[{:code :forbidden :reason "No" :path [:private]}] 0]

  ;; --- exceptions ---

  ;; api-fn throws on read → :execution-error
  (def test-crashing-api-fn
    (fn [_ctx] (throw (ex-info "Service unavailable" {}))))

  (:errors (execute test-crashing-api-fn '{:x ?x}))
  ;=>> [{:code :execution-error :reason "Service unavailable"}]

  ;; collection throws on read → :execution-error (exception propagates)
  (def throwing-read-coll
    (reify
      clojure.lang.ILookup
      (valAt [_ _] (throw (ex-info "DB connection lost" {})))
      (valAt [_ _ _] (throw (ex-info "DB connection lost" {})))))

  (:errors (execute (fn [_ctx] {:data {:broken {:items throwing-read-coll}}})
                    '{:broken {:items {{:id 1} ?x}}}))
  ;=>> [{:code :execution-error :reason "DB connection lost"}]

  ;; --- :ex->error hook ---

  ;; the hook gets the throwable and {:pattern :context}, and what it
  ;; returns is the wire error
  (let [seen (atom nil)
        res  (execute (fn [_ctx] (throw (ex-info "nope" {:type :not-found})))
                      '{:x ?x}
                      {:context   {:req 1}
                       :ex->error (fn [e hctx]
                                    (reset! seen hctx)
                                    {:code (:type (ex-data e)) :reason (ex-message e)})})]
    [(:errors res) @seen])
  ;=> [[{:code :not-found :reason "nope"}] {:pattern '{:x ?x} :context {:req 1}}]
  )

(defn- execute-pull
  "Execute pull pattern against API data. Delegates to `execute`."
  [api-fn ring-request pull-request ex->error]
  (execute api-fn (:pattern pull-request)
           {:params    (:params pull-request)
            :context   ring-request
            :ex->error ex->error}))

(defn- handle-pull [fs api-fn ring-request ex->error]
  (let [req-fmt (or (parse-content-type fs (get-in ring-request [:headers "content-type"]))
                    (first fs))
        res-fmt (negotiate-format fs (get-in ring-request [:headers "accept"]))
        body (read-body (:body ring-request))
        [req decode-ex] (when body
                          (try [(format/decode-bytes req-fmt body) nil]
                               (catch #?(:clj Exception :cljs js/Error) e
                                 [nil e])))
        response (cond
                   (nil? body)
                   (failure (error :invalid-request "Request body required"))

                   decode-ex
                   (failure (error :decode-error
                                   (str "Failed to decode: " (ex-message decode-ex))))

                   (and (map? req) (contains? req :pattern))
                   (execute-pull api-fn ring-request req ex->error)

                   :else
                   (failure (error :invalid-request "Request must contain :pattern")))
        error-codes (::error-codes (meta response))
        detected-errors (::detected-errors (meta response))
        wire-response (cond-> response
                        (seq detected-errors) (assoc :errors detected-errors))]
    (respond (response->http-status response error-codes) wire-response res-fmt)))

(defn- handle-schema [fs api-fn ring-request]
  (let [res-fmt (negotiate-format fs (get-in ring-request [:headers "accept"]))
        {:keys [schema sample]} (api-fn ring-request)
        response (if schema
                   (normalize-value (cond-> {:schema schema}
                                      sample (assoc :sample sample)))
                   (failure (error :not-found "No schema available")))]
    (respond (if (success? response) 200 404) response res-fmt)))

(defn- handle-not-found [fs ring-request]
  (respond 404 (failure (error :not-found "Not found"))
           (negotiate-format fs (get-in ring-request [:headers "accept"]))))

(defn- handle-method-not-allowed [fs allowed ring-request]
  (-> (respond 405 (failure (error :method-not-allowed (str "Allowed: " allowed)))
               (negotiate-format fs (get-in ring-request [:headers "accept"])))
      (assoc-in [:headers "Allow"] allowed)))

;;=============================================================================
;; Public Handler Constructor
;;=============================================================================

(defn make-handler
  "Create Ring handler for pull API.

   api-fn: (ring-request) -> {:data lazy-map, :schema schema-map, :errors errors-config}

   The :errors key in api-fn response configures error handling:
   - :detect - keyword or (fn [value] error-map-or-nil) to detect errors in the values a pattern reaches
   - :codes  - Map of error-type to HTTP status (merged with protocol defaults)

   collection reports its own refusals as {:error {:type .. :message ..}}:
   an api-fn that sets its own :detect must also recognize that shape.

   Options:
   - :path      - Base path (default \"/api\")
   - :ex->error - (fn [throwable {:pattern p :context ring-request}]) →
                  {:code _ :reason _}; default `default-ex->error`;
                  must not throw.
   - :formats   - the `remote.format/Format`s it speaks, by Content-Type
                  and Accept; the first when a request names none of them
                  (default `default-formats`)"
  ([api-fn] (make-handler api-fn {}))
  ([api-fn {:keys [path ex->error formats] :or {path "/api"}}]
   (when (and (some? formats) (empty? formats))
     (throw (ex-info "make-handler needs at least one format in :formats" {:formats formats})))
   (let [schema-path (str path "/_schema")
         fs          (vec (or formats default-formats))]
     (fn [request]
       (let [uri (:uri request)
             method (:request-method request)]
         (cond
           (and (= uri path) (= method :post))
           (handle-pull fs api-fn request ex->error)

           (and (= uri schema-path) (= method :get))
           (handle-schema fs api-fn request)

           (= uri path)
           (handle-method-not-allowed fs "POST" request)

           (= uri schema-path)
           (handle-method-not-allowed fs "GET" request)

           :else
           (handle-not-found fs request)))))))

^:rct/test
(comment
  ;; make-handler threads :ex->error; :context in hook is the ring request
  (let [seen    (atom nil)
        handler (make-handler test-crashing-api-fn
                              {:ex->error (fn [e hctx]
                                            (reset! seen [e hctx])
                                            (default-ex->error e))})
        resp    (handler {:request-method :post :uri "/api"
                          :headers {"content-type" "application/edn"
                                    "accept"       "application/edn"}
                          :body (encode {:pattern '{:x ?x}} :edn)})
        [e hctx] @seen]
    [(:status resp) (ex-message e) (:uri (:context hctx))])
  ;=> [500 "Service unavailable" "/api"]

  ;; a response a format cannot encode: an :encode-error the client can read
  (let [api     (fn [_] {:data {:at (java.time.LocalDate/of 2026 12 3)}})
        handler (make-handler api {:formats [(format/edn)]})
        resp    (handler {:request-method :post :uri "/api"
                          :headers {"content-type" "application/edn"}
                          :body (encode {:pattern '{:at ?at}} :edn)})]
    [(:status resp) (-> (decode (:body resp) :edn) :errors first :code)])
  ;=> [500 :encode-error]

  ;; :formats must have one
  (make-handler (fn [_] {}) {:formats []})
  ;throws=>> #:error{:message #"at least one format"}

  ;; throwing hook escapes the handler, not mislabeled :decode-error 400
  (let [handler (make-handler test-crashing-api-fn
                              {:ex->error (fn [_ _] (throw (ex-info "hook bug" {})))})]
    (handler {:request-method :post :uri "/api"
              :headers {"content-type" "application/edn"}
              :body (encode {:pattern '{:x ?x}} :edn)}))
  ;throws=>> #:error{:message "hook bug"}

  ;; malformed body is still :decode-error 400
  (let [handler (make-handler test-crashing-api-fn {})
        resp    (handler {:request-method :post :uri "/api"
                          :headers {"content-type" "application/edn"
                                    "accept"       "application/edn"}
                          :body (.getBytes "{unbalanced")})]
    [(:status resp) (-> (decode (:body resp) :edn) :errors first :code)])
  ;=> [400 :decode-error]
  )
