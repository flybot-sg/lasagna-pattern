(ns ^:no-doc sg.flybot.pullable.remote.http
  "HTTP transport implementation for pull protocol.

   Internal namespace - use sg.flybot.pullable.remote for public API."
  (:require
   [clojure.walk]
   [sg.flybot.pullable.impl :as pattern]
   [sg.flybot.pullable.sandbox :as sandbox]
   [sg.flybot.pullable.util :refer [variable?]]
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

   Contract: detect-fn must return nil (no error) or a map with :type and
   optional :message. Non-map truthy returns (e.g. strings, keywords) will
   cause downstream errors in path-walking and error classification."
  [detect]
  (when detect
    (if (keyword? detect)
      #(get % detect)
      (fn [v]
        (try
          (detect v)
          (catch #?(:clj Exception :cljs js/Error) e
            (throw (ex-info (str "Error detection function failed: "
                                 #?(:clj (.getMessage e) :cljs (.-message e)))
                            {:detect detect}
                            e))))))))

(defn- path-prefix?
  "True if `prefix` is a prefix of `path` (inclusive).
   An empty prefix [] matches any path.
   Equal paths match (e.g. [:a] is a prefix of [:a])."
  [prefix path]
  (let [pc (count prefix)
        pathc (count path)]
    (and (<= pc pathc)
         (or (zero? pc)
             (= prefix (subvec (vec path) 0 pc))))))

(defn- var-binding-sym
  "For a pattern variable symbol, return the matcher's binding symbol
   (same rule `pattern/matching-var-rewrite` uses), or nil for wildcards
   (`?_`, `?_?`, `?_*`, ...) and the bare `?` core-form marker.
   Delegates quantifier parsing to `pattern/parse-matching-var`."
  [s]
  (if-let [{:keys [sym]} (pattern/parse-matching-var s)]
    ;; Quantified: :sym is `?x` with ? prefix, or nil for ?_* etc.
    (when sym (symbol (subs (name sym) 1)))
    ;; Plain ?x or ?_ (parse-matching-var returns nil for unquantified)
    (let [nm (name s)]
      (when (and (> (count nm) 1) (not= "?_" nm))
        (symbol (subs nm 1))))))

(defn- pattern-paths
  "Walk pattern, return {path #{sym}}: each path it reaches, with the
   variables bound there. A path ends at any value that is not a non-empty
   map. Vector/sequence elements share the enclosing map path so that
   error detection covers the whole sub-pattern; individual element
   positions are not distinguished."
  [pattern]
  (letfn [(bound-sym [x]
            (cond
              (variable? x) x
              (and (seq? x) (variable? (first x))) (first x)))
          (walk [acc p prefix]
            (cond
              (and (map? p) (seq p))
              (reduce-kv (fn [a k v] (walk a v (conj prefix k))) acc p)

              (vector? p)
              (reduce (fn [a v] (walk a v prefix)) (update acc prefix (fnil into #{}) nil) p)

              :else
              (update acc prefix (fnil into #{}) (some-> (bound-sym p) var-binding-sym vector))))]
    (walk {} pattern [])))

^:rct/test
(comment
  (pattern-paths '{:a (?x :when string?) :b {:c ?_} :d "literal" :e {}})
  ;=> '{[:a] #{x} [:b :c] #{} [:d] #{} [:e] #{}}

  ;; quantifier suffixes are stripped to match matcher binding names
  (pattern-paths '{:a ?x?}) ;=> '{[:a] #{x}}

  ;; vector elements share the enclosing map path
  (pattern-paths '{:items [?first ?rest*]})
  ;=> '{[:items] #{first rest}}

  ;; path-prefix?: empty prefix matches any path
  (path-prefix? [] [:a]) ;=> true

  ;; path-prefix?: equal paths match
  (path-prefix? [:a] [:a]) ;=> true

  ;; path-prefix?: longer prefix doesn't match shorter path
  (path-prefix? [:a :b] [:a]) ;=> false
  )

(defn- error-map->errors
  "Convert error-map {path error-data} into wire-format error vectors.
   Error paths are always pattern-derived, so no filtering is needed —
   all errors are relevant by construction."
  [error-map]
  (when (seq error-map)
    (mapv (fn [[path err]]
            (cond-> {:code   (or (:type err) :unknown)
                     :reason (or (:message err) "Unknown error")}
              (seq path) (assoc :path path)))
          error-map)))

(defn- detect-path-error
  "Walk path checking for errors at each step via detect-fn.
   Only checks standard maps (via `map?` guard) — pure ILookup implementations
   pass through unchecked because `map?` returns false for reified ILookup,
   and calling detect-fn on them could trigger side effects or lazy evaluation.
   Returns [value nil] on success, [nil err-map] with :path on error."
  [data path detect-fn]
  (loop [m data, [k & ks] path, traversed []]
    (if-not k
      [m nil]
      (if-let [err (when (and detect-fn (map? m)) (detect-fn m))]
        [nil (assoc err :path traversed)]
        (recur (get m k) ks (conj traversed k))))))

^:rct/test
(comment
  (def err-detect #(get % :error))

  (detect-path-error {:a {:b 42}} [:a :b] err-detect)
  ;=> [42 nil]

  (detect-path-error {:a {:error {:type :forbidden}} :b 1} [:a :b] err-detect)
  ;=> [nil {:type :forbidden :path [:a]}]

  ;; Walks through ILookup
  (let [stub (reify clojure.lang.ILookup
               (valAt [_ k] (case k :resource {:error {:type :forbidden}} nil))
               (valAt [this k _] (.valAt this k)))]
    (detect-path-error {:role stub} [:role :resource :name] err-detect))
  ;=> [nil {:type :forbidden :path [:role :resource]}]
  )

(defn- trim-pattern
  "Remove pattern keys at or under paths in `error-paths`. Descends into
   sub-patterns only when the current path is a prefix of some error path.
   Returns trimmed pattern, or nil if all keys were removed."
  ([pattern error-paths]
   (trim-pattern pattern error-paths []))
  ([pattern error-paths current-path]
   (when (and (map? pattern)
              (not (contains? error-paths current-path)))
     (let [trimmed (reduce-kv
                    (fn [acc k v]
                      (let [child-path (conj current-path k)]
                        (cond
                          (contains? error-paths child-path)
                          acc
                          (and (map? v)
                               (some #(path-prefix? child-path %) error-paths))
                          (let [v' (trim-pattern v error-paths child-path)]
                            (if (seq v') (assoc acc k v') acc))
                          :else
                          (assoc acc k v))))
                    {}
                    pattern)]
       (when (seq trimmed) trimmed)))))

(defn- detect-read-errors
  "Pre-match error detection: walk `data` along each path through
   plain maps only. Stops at any non-map value — ILookup implementations
   are not probed, matching the contract that `{:error ...}` must live in
   plain data (errors returned from ILookup.valAt are invisible here).

   Checks detect-fn at every map encountered, including the leaf, so both
   intermediate role-gate errors and leaf errors surface. Returns
   {err-path err-data} or nil."
  [data paths detect-fn]
  (when (and detect-fn (seq paths))
    (let [errors
          (reduce
           (fn [acc path]
             (loop [m data, [k & ks] path, traversed []]
               (let [err (when (map? m) (detect-fn m))]
                 (cond
                   (not (map? m)) acc
                   err            (cond-> acc
                                    (not (contains? acc traversed))
                                    (assoc traversed err))
                   (nil? k)       acc
                   :else          (recur (get m k) ks (conj traversed k))))))
           {}
           paths)]
      (when (seq errors) errors))))

^:rct/test
(comment
  ;; trim-pattern — removes known error paths
  (trim-pattern '{:a {:x ?x} :b {:y ?y}} #{[:b]})
  ;=> '{:a {:x ?x}}

  ;; trim-pattern — nested removal
  (trim-pattern '{:section {:ok {:name ?n} :denied {:name ?d}}}
                #{[:section :denied]})
  ;=> '{:section {:ok {:name ?n}}}

  ;; trim-pattern — all keys errored → nil
  (trim-pattern '{:a {:x ?x} :b {:y ?y}} #{[:a] [:b]}) ;=> nil

  ;; trim-pattern — sub-pattern entirely empty after trim → parent removed
  (trim-pattern '{:section {:denied {:name ?d}}} #{[:section :denied]}) ;=> nil

  ;; trim-pattern — root error path trims entire pattern
  (trim-pattern '{:a ?x :b ?y} #{[]}) ;=> nil

  ;; detect-read-errors — intermediate error at role gate
  (detect-read-errors {:member {:error {:type :forbidden :message "No"}}}
                      #{[:member :posts :x]}
                      err-detect)
  ;=> {[:member] {:type :forbidden :message "No"}}

  ;; detect-read-errors: root-level error, found once for both paths
  (detect-read-errors {:error {:type :forbidden :message "Unauth"}}
                      #{[:a] [:b]}
                      err-detect)
  ;=> {[] {:type :forbidden :message "Unauth"}}

  ;; detect-read-errors — stops at ILookup (does not probe)
  (let [stub (reify clojure.lang.ILookup
               (valAt [_ k] (case k :admin {:error {:type :forbidden}} nil))
               (valAt [this k _] (.valAt this k)))]
    (detect-read-errors {:section stub} #{[:section :admin :x]} err-detect))
  ;=> nil

  ;; detect-read-errors — no errors
  (detect-read-errors {:a {:b 42}} #{[:a :b]} err-detect) ;=> nil

  ;; detect-read-errors — nil detect-fn
  (detect-read-errors {:a {:error {}}} #{[:a]} nil) ;=> nil
  )

(defn- detect-val-errors
  "Walk each path of `paths`, {path #{sym}}, in `result`'s `:val`; for paths
   `detect-fn` flags, record the error and drop the path's vars from `:vars`.
   Returns {:kept-vars <matcher vars minus errored symbols>
            :val-errs  <wire-format errors, deduped by path>}.
   `paths` drives the error walk only: `kept-vars` is seeded from
   the matcher's full `vars` so variables in vector/sequence patterns (which
   share a single enclosing path) still surface in the response.
   When `detect-fn` is nil or `paths` empty, returns {:kept-vars vars}."
  [{:keys [val vars]} paths detect-fn]
  (if (or (nil? detect-fn) (empty? paths))
    {:kept-vars vars}
    (let [{:keys [err-map errored]}
          (reduce-kv
           (fn [acc path syms]
             (let [[v e] (detect-path-error val path detect-fn)
                   err   (or e (when (map? v) (detect-fn v)))]
               (if err
                 (let [ep (or (:path err) path)]
                   (-> acc
                       (update :errored into syms)
                       (cond-> (not (contains? (:err-map acc) ep))
                         (assoc-in [:err-map ep] (dissoc err :path)))))
                 acc)))
           {:err-map {} :errored #{}}
           paths)]
      {:kept-vars (reduce dissoc vars errored)
       :val-errs  (error-map->errors err-map)})))

^:rct/test
(comment
  (def err-detect #(get % :error))

  ;; partial: one path errored, one kept
  (detect-val-errors {:val  {:pub  {:items [1 2 3]}
                             :priv {:error {:type :forbidden :message "NA"}}}
                      :vars '{all [1 2 3] secret nil}}
                     '{[:pub :items] #{all} [:priv :items] #{secret}}
                     err-detect)
  ;=>
  {:kept-vars '{all [1 2 3]}
   :val-errs  [{:code :forbidden :reason "NA" :path [:priv]}]}

  ;; leaf error: var binds directly to error map
  (:kept-vars
   (detect-val-errors {:val  {:a {:error {:type :forbidden :message "NA"}}}
                       :vars '{x {:error {:type :forbidden :message "NA"}}}}
                      '{[:a] #{x}}
                      err-detect))
  ;=> {}

  ;; dedup: multiple vars under the same error path produce one error
  (:val-errs
   (detect-val-errors {:val  {:p {:error {:type :forbidden :message "denied"}}}
                       :vars '{x nil y nil}}
                      '{[:p :a] #{x} [:p :b] #{y}}
                      err-detect))
  ;=> [{:code :forbidden :reason "denied" :path [:p]}]

  ;; no detect-fn: vars pass through
  (detect-val-errors {:val {:a 1} :vars '{x 1}} '{[:a] #{x}} nil)
  ;=> {:kept-vars '{x 1}}
  )

(defn- error-lookup
  "`coll/lookup-key` that returns a value detect-fn flags as (reduced v), so
   the matcher does not match the key's pattern against the error."
  [detect-fn]
  (if detect-fn
    (fn [m k]
      (let [v (coll/lookup-key m k)]
        (cond-> v (and (map? v) (detect-fn v)) reduced)))
    coll/lookup-key))

(defn- execute-read
  "Returns partial success when some variables resolve cleanly, or full
   failure when errors leave no variable."
  [api-fn ctx pattern opts]
  (let [{:keys [data schema errors]} (api-fn ctx)
        detect-fn    (make-detect-fn (:detect errors))
        data-err-map (when detect-fn (detect-read-errors data (keys (pattern-paths pattern)) detect-fn))
        trimmed      (if (seq data-err-map)
                       (trim-pattern pattern (set (keys data-err-map)))
                       pattern)
        data-errs    (vec (error-map->errors data-err-map))]
    (-> (if-not trimmed
          (failure data-errs)
          (let [compiled (pattern/compile-pattern
                          trimmed
                          (cond-> (assoc (select-keys opts [:resolve :eval-fn]) :lookup (error-lookup detect-fn))
                            (not (:resolve opts)) (assoc :resolve sandbox/safe-resolve)
                            (not (:eval-fn opts)) (assoc :eval-fn sandbox/safe-eval)
                            schema (assoc :schema schema :trim false)))
                result   (compiled (pattern/vmr data))
                {:keys [kept-vars val-errs]}
                (detect-val-errors result (pattern-paths trimmed) detect-fn)
                all-errs (into data-errs val-errs)]
            (cond
              (pattern/failure? result)
              (let [perr (match-failure->error result)]
                (failure
                 (if (some #(path-prefix? (:path %) (:path perr)) all-errs)
                   all-errs
                   (conj all-errs perr))))
              (and (seq all-errs) (empty? kept-vars))
              (failure all-errs)
              :else
              (cond-> (success (:val result) kept-vars)
                schema (pattern/restrict-vars result)
                (seq all-errs) (vary-meta assoc ::detected-errors all-errs)))))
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

  ;; --- read: error detection ---

  ;; partial success: good branch succeeds, error branch in metadata
  (let [r (execute test-api-fn '{:public {:items ?all} :private {:items ?secret}})]
    [(get r 'all) (::detected-errors (meta r))])
  ;=>> [vector? [{:code :forbidden :reason "Not authorized" :path [:private]}]]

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

  ;; write to a path the schema does not declare → :schema-violation
  (:errors (execute test-api-fn '{:missing {[nil {:id 1}] ?r}}))
  ;=>> [{:code :schema-violation}]

  ;; write through error map (role-gated) → :forbidden (detected before collection)
  (:errors (execute test-api-fn '{:private {:items {[nil {:name "X"}] ?r}}}))
  ;=>> [{:code :forbidden :reason "Not authorized" :path [:private]}]

  ;; --- exceptions ---

  ;; api-fn throws on read → :execution-error
  (def test-crashing-api-fn
    (fn [_ctx] (throw (ex-info "Service unavailable" {}))))

  (:errors (execute test-crashing-api-fn '{:x ?x}))
  ;=>> [{:code :execution-error :reason "Service unavailable"}]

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

   Collections return errors as data: {:error {:type :forbidden :message \"...\"}}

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
