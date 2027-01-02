(ns ^:no-doc sg.flybot.lasagna.remote.http
  "HTTP transport implementation for pull protocol.

   Internal namespace - use sg.flybot.lasagna.remote for public API."
  (:require
   [clojure.walk :as walk]
   [sg.flybot.lasagna.pattern.impl :as pattern]
   [sg.flybot.lasagna.pattern.sandbox :as sandbox]
   [sg.flybot.lasagna.pattern.schema :as schema]
   [sg.flybot.lasagna.collection :as coll]
   [sg.flybot.lasagna.remote.format :as format]
   #?(:clj [clojure.java.io :as io]))
  #?(:clj (:import [java.io ByteArrayInputStream])))

;;=============================================================================
;; Content Types & Negotiation
;;=============================================================================
(def ^:private default-formats
  "The formats a handler speaks unless given `:formats`: those of
   `remote.format/formats`, transit+json first, not strict (a value with no
   handler is left to the format: transit writes a record as a map, and a
   format throws for what it cannot write, EDN too)."
  (format/formats {:strict? false}))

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
   for one of `remote.format/formats` (see `format-of`). Options: `:handlers`,
   with a keyword. Throws for a value the format cannot write."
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

;;=============================================================================
;; Pattern Parameterization
;;=============================================================================
(defn- resolve-params
  "`pattern` with each $-prefixed symbol `params` names replaced by its value,
   as (? :val value) where `pattern` takes a pattern: a param is compared, and
   never works as a pattern itself."
  {:examples
     {;; as is in a key, an option and a predicate, a nil value too, and else as a value to compare
      ['{:a {[$q $v] ?r} :b (?x :default $q) :c $p :d [$v] :e (? :pred $f)}
       '{:q {:id 1} :v nil :p (? :any) :f odd?}]
        (partial =
                 '{:a {[{:id 1} nil] ?r}
                   :b (?x :default {:id 1})
                   :c (? :val (? :any))
                   :d [(? :val nil)]
                   :e (? :pred odd?)})}}
  [pattern params]
  (let [params
          (into {} (map (fn [[k v]] [(symbol (str "$" (name k))) v])) params)
        marks (into {} (map (fn [k] [k (gensym "param")])) (keys params))]
    (walk/postwalk-replace
      (into params (map (fn [[k mark]] [mark (list '? :val (params k))])) marks)
      (pattern/rewrite-pattern pattern [marks]))))

(defn- missing-param
  "The first $-prefixed symbol of `pattern` that `params` does not name, or
   nil."
  [pattern params]
  (let [named (into #{} (map #(str "$" (name %))) (keys params))]
    (some #(when (and (symbol? %) (re-find #"^\$." (str %)) (not (named (str %)))) %)
          (tree-seq coll? seq pattern))))

;;=============================================================================
;; Response Helpers
;;=============================================================================

(defn- with-path
  "Wire error `err` at `path`, without a write key: it holds the data of the
   write, and the path to its collection tells which write failed."
  [err path]
  (if-let [path (seq (remove coll/write-key? path))]
    (assoc err :path (vec path))
    err))

(defn- error [code reason & [path]]
  (with-path {:code code :reason reason} path))

(defn- failure [err]
  {:errors (if (sequential? err) err [err])})

(defn- refusal->error
  "Wire error of `v`, a coll/error value at `path`."
  [v path]
  (let [{:keys [type message]} (::coll/error v)]
    (error (or type :unknown) (or message "Unknown error") path)))

(defn default-ex->error
  "Exception → an :execution-error with a fixed text, or the wire error of its
   ex-data when that is a coll/error.
   Compose with it in :ex->error to log then delegate."
  {:examples {;; the message of the exception stays on the server
              [(ex-info "boom" {})] (partial =
                                             {:code :execution-error
                                              :reason "Internal server error"})
              ;; a coll/error the exception carries
              [(ex-info "No index" (coll/error :invalid-query "No index"))]
                (partial = {:code :invalid-query :reason "No index"})}}
  ([e] (default-ex->error e nil))
  ([e _]
   (if (coll/error? (ex-data e))
     (refusal->error (ex-data e) nil)
     (error :execution-error "Internal server error"))))

(defn- print-ex->error
  "The :ex->error of an app that gives none: `default-ex->error`, with a warning
   on stderr (the console in ClojureScript) for an exception it hides."
  [e context]
  (when-not (coll/error? (ex-data e))
    (let [message (or (ex-message e) (str e))]
      #?(:cljs (js/console.warn "remote: exception, give :ex->error to log it -" message)
         :default (binding [*out* *err*]
                    (println "remote: exception, give :ex->error to log it -" message)))))
  (default-ex->error e context))

(defn- success? [response]
  (not (contains? response :errors)))

(def ^:private protocol-error-codes
  "HTTP status codes for protocol-level errors (not app-specific)."
  {:invalid-request    400
   :decode-error       400
   :encode-error       500
   :schema-violation   403
   :forbidden          403
   :invalid-pattern    422
   :invalid-query      422
   :invalid-mutation   422
   :binding-conflict   422
   :match-failure      422
   :not-found          404
   :method-not-allowed 405
   :execution-error    500})

(defn- response->http-status
  "Determine HTTP status code from response.
   Success returns 200, errors return code based on error type.
   Uses protocol-error-codes merged with app-provided error-codes."
  {:examples {;; the status the app gives a code, else 500
              [{:errors [{:code :custom}]} {:custom 418}] 418
              [{:errors [{:code :unknown}]} nil] 500}}
  ([response] (response->http-status response nil))
  ([response error-codes]
   (if (success? response)
     200
     (let [code (get-in response [:errors 0 :code])
           all-codes (merge protocol-error-codes error-codes)]
       (get all-codes code 500)))))

(defn- match-failure->error
  "Convert pattern MatchFailure to response error."
  [{:keys [reason matcher-type path]}]
  (error (case matcher-type
           :schema  :schema-violation
           :pattern :invalid-pattern
           :bind    :binding-conflict
           :match-failure)
         reason
         path))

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

(defn- encoded-failure
  "The bytes in `fmt` of a response with `err` as an `:encode-error`; with a
   fixed text in place of `err` when `err` does not encode either."
  {:examples {;; the reason the app gives is kept
              [(format/edn) {:code :custom :reason "No"}]
                #(= {:errors [{:code :encode-error :reason "No"}]}
                    (format/decode-bytes (format/edn) %))
              ;; an error that holds a value the format cannot write
              [(format/edn) {:code :custom :reason "No" :cause inc}]
                #(= {:errors [{:code :encode-error
                               :reason "Internal server error"}]}
                    (format/decode-bytes (format/edn) %))}}
  [fmt err]
  (try (format/encode-bytes fmt (failure (assoc err :code :encode-error)))
       (catch #?(:clj Throwable
                 :cljs :default)
         _
         (format/encode-bytes fmt
                              (failure (error :encode-error
                                              "Internal server error"))))))

(defn- respond
  "The Ring response with `status` and `response` encoded in `fmt`. A
   response that does not encode (e.g. it holds a value the format cannot
   write) becomes an `:encode-error` with the reason of `ex->error`, or a
   fixed one when that does not encode either: 500, or 200 when a write ran."
  ([status response fmt] (respond status response fmt default-ex->error))
  ([status response fmt ex->error]
   (let [[status body]
           ;; recovered here: the client gets an error it can read, not a bare 500
           (try [status (format/encode-bytes fmt response)]
                (catch #?(:clj Throwable
                          :cljs :default)
                  e
                  [(if (::wrote? (meta response)) 200 500)
                   (encoded-failure fmt (ex->error e))]))]
     {:status status
      :headers {"Content-Type" (format/media-type fmt)}
      :body #?(:clj (ByteArrayInputStream. body)
               :cljs body)})))

(defn- misplaced-write
  "A write key of `pattern` that is not the only key of a map nested from
   the root."
  ([pattern] (misplaced-write pattern true))
  ([p from-root?]
   (cond
     (map? p)  (or (when-not (and from-root? (= 1 (count p)))
                     (first (filter coll/write-key? (keys p))))
                   (some (fn [[k v]] (misplaced-write v (and from-root? (not (coll/write-key? k))))) p))
     (coll? p) (or (when (and (seq? p) (= '(? :map) (take 2 p)))
                     (first (filter coll/write-key? (take-nth 2 (drop 2 p)))))
                   (some #(misplaced-write % false) p)))))

(defn- without-writes
  "`pattern` without the write keys of its maps nested from the root, nor
   the maps that hold only writes."
  {:examples
     {;; a map of writes only goes, at any depth; an empty map of the client stays
      ['{:a {:b {[nil {:x 1}] ?r}} :c {:d {[nil {:x 1}] ?s} :e ?e} :f {}}]
        (partial = '{:c {:e ?e} :f {}})}}
  [pattern]
  (if (map? pattern)
    (into {}
          (keep (fn [[k v]]
                  (when-not (coll/write-key? k)
                    (let [reads (without-writes v)]
                      (when (or (= {} v) (not= {} reads)) [k reads])))))
          pattern)
    pattern))

(defn- read-backs
  "[path read-back] of each write key in maps nested from the root of
   `pattern`, its path ending with the write key."
  [pattern]
  (when (map? pattern)
    (mapcat (fn [[k v]]
              (if (coll/write-key? k)
                [[[k] v]]
                (map (fn [[p rb]] [(into [k] p) rb]) (read-backs v))))
            pattern)))

(defn- branch-by-value?
  "True when the schema of a key on `path` in `schema` depends on the value, as
   under a Malli :multi. The raw data of a write is not checked against the
   branch of the value, and its read-back holds no tag."
  [schema path]
  (loop [s schema, [k & ks] path]
    (let [info                   (schema/get-schema-info s)
          {:keys [child-schema]} (schema/narrow info :map)]
      (cond
        (schema/by-value? info k) true
        (and ks child-schema) (recur (child-schema k) ks)
        :else false))))

(defn- partial-errors
  "The :errors of `response`, a partial success."
  [response]
  (:sg.flybot.lasagna.remote/errors (meta response)))

(defn- compile-opts
  "compile-pattern options: sandboxed unless `opts` give :resolve and
   :eval-fn, with a limit on steps that the `parts` of the request share, and
   coll/error values opaque."
  [opts schema parts]
  (cond-> {:resolve   (or (:resolve opts) sandbox/safe-resolve)
           :eval-fn   (or (:eval-fn opts) sandbox/safe-eval)
           :max-steps (quot sandbox/max-steps parts)
           :opaque    coll/error?}
    schema (assoc :schema schema)))

(defn- add-failure
  "`acc` with match failure `f`: the coll/error value a test met goes to the
   opaque values of the result, which hold one per path, and any other
   failure to the errors."
  [acc {:keys [matcher-type path value] :as f}]
  (if (= :opaque matcher-type)
    (assoc-in acc [:result :opaque (vec path)] value)
    (update acc :errs conj (match-failure->error f))))

(defn- attempt
  "`f` of `acc`, or `acc` with an error at `path` when `f` throws: what ran
   before stays in the response. On the JVM an Error counts too, such as a
   failed :pre."
  [acc path ex->error f]
  (try (f acc)
       (catch #?(:clj Throwable :cljs :default) e
         (update acc :errs conj (with-path (ex->error e) path)))))

(defn- add-match
  "`acc` with the variables `matcher` binds in `data`, realized and merged
   into its result. A failure, or a binding conflict at `path`, goes to its
   errors."
  [acc matcher data path]
  (let [m (matcher (pattern/vmr data))]
    (if (pattern/failure? m)
      (add-failure acc m)
      (let [r (pattern/merge-vars (:result acc) (update m :vars coll/realize))]
        (if (pattern/failure? r)
          (add-failure acc (assoc r :path path))
          (-> acc (assoc :result r) (update :matches conj m)))))))

(defn- run-write
  "`acc` once the write key at `path` in `data` ran and `read-back`, its
   compiled read-back, matched what it returned. A write under a coll/error
   value does not run: that value goes to the opaque values of the result."
  [acc data path read-back ex->error]
  (let [[target at] (reduce (fn [[v at] k] (if (coll/error? v) (reduced [v at]) [(get v k) (conj at k)]))
                            [data []]
                            (pop path))]
    (if (coll/error? target)
      (assoc-in acc [:result :opaque at] target)
      (let [v (coll/run-key target (peek path))]
        (if (coll/error? v)
          (update acc :errs conj (refusal->error v path))
          (attempt (assoc acc :wrote? true) path ex->error
                   #(add-match % read-back (assoc-in {} path v) path)))))))

(defn- run-parts
  "Runs each of `writes`, then matches `reads` against `data`. Returns the
   variables with the errors, and whether a write ran, in their metadata.
   Returns a failure instead when there are errors, but no variable bound
   and no write ran."
  [data writes reads ex->error]
  (let [step (fn [acc path f] (attempt acc path ex->error f))
        acc  (reduce (fn [acc [path read-back]] (step acc path #(run-write % data path read-back ex->error)))
                     {:result (pattern/vmr nil) :errs [] :matches [] :vars {}}
                     writes)
        {:keys [result errs wrote? vars]}
        (-> acc
            (step [] #(add-match % reads data []))
            (step [] (fn [{:keys [result matches] :as acc}]
                       (assoc acc :vars (reduce pattern/restrict-vars
                                                (into {} (remove (comp pattern/unknown? val)) (:vars result))
                                                matches)))))
        errs (into (mapv (fn [[path v]] (refusal->error v path)) (:opaque result)) errs)]
    (if (and (seq errs) (empty? vars) (not wrote?))
      (failure errs)
      (cond-> vars
        wrote? (vary-meta assoc ::wrote? true)
        (seq errs) (vary-meta assoc :sg.flybot.lasagna.remote/errors errs)))))

(defn- schema-of
  "The info of the :schema of `api`, or nil when it has no such key. Throws when
   it is no schema."
  [{:keys [schema] :as api}]
  (when (contains? api :schema)
    (when-not schema
      (throw (ex-info ":schema has no value. Give a schema, or remove the key to check nothing" {})))
    (schema/get-schema-info schema)))

(defn- execute-pattern
  "Compiles each write of `pattern` with its read-back, and its reads, then
   runs them. Runs nothing when a write key is misplaced or a part does not
   compile."
  [api-fn ctx pattern opts ex->error]
  (let [{:keys [data errors] :as api} (api-fn ctx)
        schema (schema-of api)]
    (when-let [ks (seq (remove #{:codes} (keys errors)))]
      (throw (ex-info (str ":errors takes only :codes, got " (pr-str ks)) {:keys ks})))
    (-> (if (misplaced-write pattern)
          (failure (error :invalid-pattern "A write must be the only key of a map nested from the root"))
          (let [backs  (read-backs pattern)
                copts  (compile-opts opts schema (inc (count backs)))
                writes (mapv (fn [[path rb]] [path (pattern/compile-pattern (assoc-in {} path rb) copts)]) backs)
                reads  (pattern/compile-pattern (without-writes pattern) copts)]
            (if-let [f (some pattern/compile-failure (cons reads (map peek writes)))]
              (failure (match-failure->error f))
              (if-let [path (when schema (some #(when (branch-by-value? schema %) %) (map first writes)))]
                (failure (error :invalid-pattern "A write cannot go under a schema that picks its branch from the value" path))
                (run-parts data writes reads ex->error)))))
        (vary-meta assoc ::error-codes (:codes errors)))))

(defn execute
  "Execute a pull pattern against an api-fn. Returns vars map or {:errors [...]}.
   On partial success, the errors are in the metadata, under
   :sg.flybot.lasagna.remote/errors.

   Used by both the Ring handler and direct callers (e.g., browser sandbox).

   api-fn:  (fn [context] {:data ... :schema ... :errors ...})
   pattern: Clojure data structure (EDN)
   opts:    {:params    {...}  ; $-param substitution
             :resolve   fn     ; symbol resolver (default: safe whitelist)
             :eval-fn   fn     ; form evaluator (default: blocked)
             :context   map    ; passed to api-fn (default: {})
             :ex->error fn}    ; (fn [throwable {:pattern p :context ctx}]) →
                               ; {:code _ :reason _}; default
                               ; `default-ex->error` and a warning on stderr;
                               ; must not throw"
  ([api-fn pattern] (execute api-fn pattern {}))
  ([api-fn pattern opts]
   (let [ctx       (or (:context opts) {})
         ex->error #((or (:ex->error opts) print-ex->error) % {:pattern pattern :context ctx})]
     (try
       ;; first, as each step after it recurs into the pattern
       (if (some sandbox/too-deep? [pattern (:params opts)])
         (failure (error :invalid-pattern "Pattern too deeply nested"))
         (if-let [param (missing-param pattern (:params opts))]
           (failure (error :invalid-pattern (str "No value for " param)))
           (execute-pattern api-fn ctx (resolve-params pattern (:params opts)) opts ex->error)))
       (catch #?(:clj Throwable :cljs :default) e
         (failure (ex->error e)))))))

(defn- execute-pull
  "Execute pull pattern against API data. Delegates to `execute`."
  [api-fn ring-request pull-request ex->error]
  (execute api-fn (:pattern pull-request)
           {:params    (:params pull-request)
            :context   ring-request
            :ex->error ex->error}))

(defn- named-params?
  "Whether `params` is nil or a map of names to values."
  [params]
  (or (nil? params)
      (and (map? params) (every? (some-fn ident? string?) (keys params)))))

(defn- handle-pull [fs api-fn ring-request ex->error]
  (let [req-fmt (or (parse-content-type fs (get-in ring-request [:headers "content-type"]))
                    (first fs))
        res-fmt (negotiate-format fs (get-in ring-request [:headers "accept"]))
        body (read-body (:body ring-request))
        [req decode-ex] (when body
                          ;; a body nested too deep overflows the stack
                          (try [(format/decode-bytes req-fmt body) nil]
                               (catch #?(:clj Throwable :cljs :default) e
                                 [nil e])))
        response (cond
                   (nil? body)
                   (failure (error :invalid-request "Request body required"))

                   decode-ex
                   (failure (error :decode-error
                                   (str "Failed to decode: " (ex-message decode-ex))))

                   (not (and (map? req) (contains? req :pattern)))
                   (failure (error :invalid-request "Request must contain :pattern"))

                   (not (named-params? (:params req)))
                   (failure (error :invalid-request ":params must be a map of names to values"))

                   :else
                   (execute-pull api-fn ring-request req ex->error))
        error-codes (::error-codes (meta response))
        errs (partial-errors response)
        wire-response (cond-> response
                        (seq errs) (assoc :errors errs))]
    (respond (response->http-status response error-codes) wire-response res-fmt
             #(ex->error % {:pattern (:pattern req) :context ring-request}))))

(defn- handle-schema [fs api-fn ring-request ex->error]
  (let [res-fmt (negotiate-format fs (get-in ring-request [:headers "accept"]))
        ex->error #(ex->error % {:context ring-request})
        response (try
                   (let [{:keys [schema sample] :as api} (api-fn ring-request)]
                     (if (schema-of api)
                       (coll/realize (cond-> {:schema (schema/form schema)}
                                       sample (assoc :sample sample)))
                       (failure (error :not-found "No schema available"))))
                   (catch #?(:clj Throwable :cljs :default) e
                     (failure (ex->error e))))]
    (respond (response->http-status response) response res-fmt ex->error)))

(defn- handle-not-found [fs ring-request]
  (respond 404 (failure (error :not-found "Not found"))
           (negotiate-format fs (get-in ring-request [:headers "accept"]))))

(defn- handle-method-not-allowed [fs allowed ring-request]
  (-> (respond 405 (failure (error :method-not-allowed (str "Allowed: " allowed)))
               (negotiate-format fs (get-in ring-request [:headers "accept"])))
      (assoc-in [:headers "Allow"] allowed)))

(defn- outcome
  "What comes of `answer`, a function of a request to its response, for
   `request`, as data: [:respond response], or [:raise throwable] when it
   throws."
  {:examples {[:status {:status 200}] [:respond 200]
              ;; no response is still an answer
              [:status {}] [:respond nil]
              ;; what is thrown is told, not thrown on
              [(fn [_] (throw (ex-info "down" {}))) {}]
                #(= [:raise "down"] (update % 1 ex-message))}}
  [answer request]
  (try [:respond (answer request)]
       (catch #?(:clj Throwable
                 :cljs :default)
         e
         [:raise e])))

;;=============================================================================
;; Public Handler Constructor
;;=============================================================================
(defn make-handler
  "Create Ring handler for pull API.

   The handler can be called in both Ring ways: with the request alone,
   returning the response, or with request, respond and raise, giving respond
   the same response. Raise is given only what the call with the request alone
   throws, not what respond throws.

   api-fn: (ring-request) -> {:data lazy-map, :schema schema, :errors errors-config}

   A `coll/error` value the pattern meets fails its path. The :errors key
   of the api-fn response maps the :type of that error to a status:
   - :codes  - Map of error-type to HTTP status (merged with protocol defaults)

   Options:
   - :path      - Base path (default \"/api\")
   - :ex->error - (fn [throwable {:pattern p :context ring-request}]) →
                  {:code _ :reason _}; default `default-ex->error`, which
                  hides the exception, and a warning on stderr. The place to
                  log it. Must not throw. A GET of the schema has no :pattern.
   - :formats   - the `remote.format/Format`s it speaks, by Content-Type
                  and Accept; the first when a request names none of them
                  (default `(remote.format/formats {:strict? false})`)"
  ([api-fn] (make-handler api-fn {}))
  ([api-fn {:keys [path ex->error formats] :or {path "/api"}}]
   (when (and (some? formats) (empty? formats))
     (throw (ex-info "make-handler needs at least one format in :formats"
                     {:formats formats})))
   (let [schema-path (str path "/_schema")
         fs (vec (or formats default-formats))
         ex->error (or ex->error print-ex->error)
         answer (fn [request]
                  (let [uri (:uri request)
                        method (:request-method request)]
                    (cond (and (= uri path) (= method :post))
                            (handle-pull fs api-fn request ex->error)
                          (and (= uri schema-path) (= method :get))
                            (handle-schema fs api-fn request ex->error)
                          (= uri path)
                            (handle-method-not-allowed fs "POST" request)
                          (= uri schema-path)
                            (handle-method-not-allowed fs "GET" request)
                          :else (handle-not-found fs request))))]
     (fn
       ([request] (answer request))
       ([request respond raise]
        ;; called outside the try of `outcome`: what respond throws is not
        ;; given to raise as well
        (let [[way value] (outcome answer request)]
          (case way
            :respond (respond value)
            :raise (raise value))))))))
