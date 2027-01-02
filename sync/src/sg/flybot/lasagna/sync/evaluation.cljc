(ns sg.flybot.lasagna.sync.evaluation
  "Run an untrusted pattern against a data tree that may fail, and answer plain data.

   Owns how a pattern is compiled (sandboxed unless the options say otherwise, with their `:schema` and rules), how a data tree is built and read, how what a pattern binds becomes plain data that can be diffed and sent, and how a failure of any of these becomes an error as data: `{:error {:type :message :path?}}`. What was thrown goes only to the `:on-unavailable` fn, never into the error.

   Knows nothing of subscriptions, versions, messages or replicas: `sg.flybot.lasagna.sync` builds those on it, and this namespace never uses that one."
  (:require [sg.flybot.lasagna.pattern.schema :as schema]
            [sg.flybot.lasagna.pattern.sandbox :as sandbox]
            [sg.flybot.lasagna.pattern.impl :as impl]
            [clojure.walk :as walk]
            sg.flybot.lasagna.sync.path))

;;=============================================================================
;; Errors
;;=============================================================================
(defn ^:no-doc error
  "Error as data, shaped like `collection` errors."
  ([type message] (error type message nil))
  ([type message path]
   {:error (cond-> {:type type :message message}
             (some? path) (assoc :path path))}))

(defn- ex-message*
  [e]
  #?(:clj (or (ex-message e) (str (class e)))
     :cljs (or (ex-message e) (str e))))

(defn- owned-failure
  "The original of `e` when `call-owned` tagged it, else nil."
  {:examples {[(ex-info "no user" {})] nil
              [(ex-info "no user" {:type :db})] nil
              ;; what reading the data throws is not tagged
              [#?(:clj (OutOfMemoryError. "heap")
                  :cljs (js/Error. "heap"))]
                nil}}
  [e]
  (when (::owned (ex-data e)) (ex-cause e)))

(defn ^:no-doc from-tree
  "`(f)`, which builds or reads a data tree: a subscriber's, or the
   registry's `:source`. Whatever it throws, on the JVM any `Throwable`, e.g. a
   failed assertion, is rethrown as an exception tagged as the tree's failure,
   its cause the original, for `attempt`: a lazy tree, e.g. one querying a
   database as it is read, can fail at any read. Only what `call-owned` tagged,
   e.g. being out of memory in `:realize`, is no failure of the tree: its
   original is thrown."
  [f]
  (try (f)
       (catch #?(:clj Throwable
                 :cljs :default)
         e
         (throw (or (owned-failure e)
                    (when (:sg.flybot.lasagna.sync/unreadable (ex-data e)) e)
                    (ex-info "Data unavailable"
                             {:sg.flybot.lasagna.sync/unreadable true}
                             e))))))

(defn ^:no-doc report-unavailable
  "The default `:on-unavailable` of a registry: a warning on stderr (the
   console in ClojureScript)."
  [e context]
  #?(:cljs (js/console.warn "sync: exception" (pr-str context) (ex-message* e))
     :default (binding [*out* *err*]
                (println "sync: exception" (pr-str context)
                         "-" (ex-message* e)))))

(defn- process-failure?
  "True when `e` is about the process or the thread and not about what was run,
   e.g. being out of memory. Stack exhaustion is not: it is about how deep the
   pattern or the data is. Never true in ClojureScript."
  {:examples {[(ex-info "no user" {})] false
              [#?(:clj (AssertionError. "no")
                  :cljs (js/Error. "no"))]
                false
              [#?(:clj (StackOverflowError.)
                  :cljs (js/Error. "deep"))]
                false
              [#?(:clj (OutOfMemoryError. "heap")
                  :cljs (js/Error. "heap"))]
                #?(:clj true
                   :cljs false)}}
  [e]
  #?(:clj (and (not (instance? StackOverflowError e))
               (or (instance? VirtualMachineError e) (instance? ThreadDeath e)))
     :cljs false))

(defn- guard-failures
  "`(f)`, with what it throws besides exceptions thrown as one, its cause the
   original, so that the catches here take it as any other failure: e.g. stack
   exhaustion, as the matcher nests a call per optional of a flat pattern, or a
   failed assertion in a predicate or in lazy data. The message is fixed, as a
   client may see it, and names only `what` failed, e.g. \"Pattern\". What is
   about the process or the thread, see `process-failure?`, passes.
   ClojureScript needs nothing: `:default` catches all there."
  [what f]
  #?(:clj (try (f)
               (catch Exception e (throw e))
               (catch StackOverflowError e
                 (throw (ex-info (str what " too large") {} e)))
               (catch Throwable e
                 (throw (if (process-failure? e)
                          e
                          (ex-info (str what " failed") {} e)))))
     :cljs (f)))

(defn- report
  "Call the `:on-unavailable` fn of `opts`, when there is one. Whatever it
   throws, on the JVM any `Throwable`, is dropped."
  [opts e context]
  (when-let [f (:on-unavailable opts)]
    (try (f e context)
         (catch #?(:clj Throwable
                   :cljs :default)
           _
           nil))))

(defn ^:no-doc attempt
  "`(f)`, or `[::unavailable error]` when a data tree failed in it (see
   `from-tree`), e.g. its database failed. That is never taken for a tree
   that shows nothing: an empty snapshot would wipe the client, and its
   pending changes would be refused as forbidden. The failure goes to the
   `:on-unavailable` fn of `opts`, with `context`. Anything else `f`
   throws, e.g. a bug in sync's own code, is rethrown."
  [opts context f]
  (try (f)
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (if (:sg.flybot.lasagna.sync/unreadable (ex-data e))
           (do (when-let [cause (ex-cause e)] (report opts cause context))
               [:sg.flybot.lasagna.sync/unavailable
                (:error (error :unavailable (ex-message e)))])
           (throw e)))))

(defn ^:no-doc unavailable?
  [x]
  (and (vector? x) (= :sg.flybot.lasagna.sync/unavailable (first x))))

;;=============================================================================
;; Running patterns
;;=============================================================================
(def ^:private compile-opt-keys [:schema :resolve :eval-fn :rules :only])

(defn- schema-error
  "The `:invalid-schema` error map of `schema`, or nil when it is a schema or
   nil. However checking it fails, it is no schema."
  [schema]
  (try (guard-failures "Schema"
                       (fn []
                         (some-> schema
                                 schema/get-schema-info)))
       nil
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (error :invalid-schema (ex-message* e)))))

(defn- refusal
  "The `{:type :message}` of `v` when it is an error value, else nil: what
   `collection/error` makes, known by its key as sync does not depend on that
   namespace, or a map of nothing but an `:error` with a keyword `:type` and a
   string `:message`. Any other map with an `:error` is data."
  {:examples {[{:error {:type :forbidden :message "No"}}] {:type :forbidden
                                                           :message "No"}
              [{:sg.flybot.lasagna.collection/error {:type :forbidden
                                                     :message "No"}}]
                {:type :forbidden :message "No"}
              [{:sg.flybot.lasagna.collection/error nil}]
                {:type :unknown :message "Unknown error"}
              ;; ordinary data in an :error field
              [{:error "disk full"}] nil
              [{:error {:type :io}}] nil
              [{:name "import" :error {:type :io :message "disk full"}}] nil
              [{}] nil
              [nil] nil}}
  [v]
  ;; a sorted map compares its keys, and may throw on a keyword
  (when (and (map? v) (not (sorted? v)))
    (if (contains? v :sg.flybot.lasagna.collection/error)
      (let [e (:sg.flybot.lasagna.collection/error v)]
        {:type (or (:type e) :unknown)
         :message (or (:message e) "Unknown error")})
      (when (and (contains? v :error) (= 1 (count v)))
        (let [e (:error v)]
          (when (and (map? e) (keyword? (:type e)) (string? (:message e)))
            (select-keys e [:type :message])))))))

(defn- error-value?
  "True when `v` is an error value, see `refusal`."
  {:examples {[{:error {:type :forbidden :message "No"}}] true
              [{:error "disk full"}] false
              [nil] false}}
  [v]
  (some? (refusal v)))

(defn ^:no-doc call-owned
  "`f`, a fn that the options give, e.g. `:realize`, applied to `args`. A
   `process-failure?` that it throws is thrown as an exception tagged as the
   fn's own, its cause the original: so it is told from one that reading the
   data throws. To be called within `from-tree` or a match, which throw the
   original on. Anything else it throws passes as it is."
  {:examples {[inc [1]] 2 [+ [1 2 3]] 6 [(constantly nil) [1]] nil}}
  [f args]
  #?(:clj (try (apply f args)
               (catch Throwable e
                 (throw (if (process-failure? e)
                          (ex-info "Process failure" {::owned true} e)
                          e))))
     :cljs (apply f args)))

(defn- owned-value
  "`v`, which a `:resolve` or `:eval-fn` of the options answered. A fn, or a var
   of one, becomes a fn that runs it by `call-owned`; anything else stays."
  {:examples {[nil] nil [3] 3 [:a] :a}}
  [v]
  #?(:clj (let [f (if (var? v) @v v)]
            (if (fn? f) (fn [& args] (call-owned f args)) v))
     :cljs v))

(defn- compile-opts
  "The pattern compiler's options from `opts`, over the sandbox's. A `:resolve`
   or `:eval-fn` that is nil or false counts as not given, so the sandbox's own
   stays in force for it; the fns that a given one answers are run by
   `call-owned`. Error values in the data are opaque, so that no match looks
   into one."
  [opts]
  (merge sandbox/opts
         {:opaque error-value?}
         (cond-> (select-keys opts compile-opt-keys)
           (not (:resolve opts)) (dissoc :resolve)
           (:resolve opts) (update :resolve #(comp owned-value %))
           (not (:eval-fn opts)) (dissoc :eval-fn)
           (:eval-fn opts) (update :eval-fn #(comp owned-value %)))))

(defn ^:no-doc compile*
  "Compile `pattern`, sandboxed unless `opts` give their own `:resolve` /
   `:eval-fn` (nil or false is not giving one). Returns `{:matcher f}`, an
   `:invalid-schema` error map when the `:schema` of `opts` is no schema or
   cannot be checked, or an `:invalid-pattern` one, however compiling fails
   (see `guard-failures`). The metadata of the matcher has `::reads`, a no-arg
   fn answering the paths the pattern reads."
  [pattern opts]
  (or (schema-error (:schema opts))
      ;; a client's pattern is untrusted input: however it fails to compile, it
      ;; is that subscription's :invalid-pattern, refused without harm
      (try (guard-failures
             "Pattern"
             (fn []
               (sandbox/check-depth! pattern)
               (let [m (impl/compile-pattern pattern (compile-opts opts))]
                 (if-let [f (impl/compile-failure m)]
                   (error :invalid-pattern (:reason f))
                   {:matcher (vary-meta m
                                        assoc
                                        ::reads
                                        #(sg.flybot.lasagna.sync.path/reads
                                           pattern
                                           opts))}))))
           (catch #?(:clj Exception
                     :cljs :default)
             e
             (error :invalid-pattern (ex-message* e))))))

(defn- plain-node
  [node]
  (cond (or (nil? node) (map? node) (vector? node) (set? node) (string? node))
          node
        (or (seq? node) (sequential? node)) (vec (seq node))
        ;; a collection object, e.g. a lasagna collection bound to a variable
        (and (coll? node) (seqable? node)) (vec (seq node))
        #?(:clj (instance? clojure.lang.Seqable node)
           :cljs (satisfies? ISeqable node))
          (vec (seq node))
        :else node))

(defn ^:no-doc plain
  "Turn a result into plain data so it can be diffed and sent: `realize` is
   applied to every node first, then seqs, sequential values and seqable
   collection objects become vectors."
  [realize x]
  (walk/prewalk (comp plain-node realize) x))

(defn- first-refusal
  "The error map of one of `met`, error values by their paths, or nil when
   there are none: the same one in whatever order they were met."
  {:examples {[{[:b] {:error {:type :forbidden :message "B"}}
                [:a] {:error {:type :not-found :message "A"}}}]
                {:error {:type :not-found :message "A" :path [:a]}}
              [{}] nil
              [nil] nil}}
  [met]
  (when-let [[path v] (first (sort-by (comp pr-str key) met))]
    (let [{:keys [type message]} (refusal v)] (error type message path))))

(defn- met-in-match
  "The error values, by their paths, that the match with result or failure `r`
   came upon."
  {:examples {[{:opaque {[:a] {:error {:type :t :message "m"}}}}]
                {[:a] {:error {:type :t :message "m"}}}
              [{:vars {}}] nil}}
  [r]
  (if (impl/failure? r)
    (when (= :opaque (:matcher-type r)) {(vec (:path r)) (:value r)})
    (:opaque r)))

(defn- when-readable
  "`(f)`, or nil when it fails."
  {:examples {[(fn [] 1)] 1 [(fn [] (throw (ex-info "no" {})))] nil}}
  [f]
  (try (guard-failures "Data" f)
       (catch #?(:clj Exception
                 :cljs :default)
         _
         nil)))

(defn- refusal-on
  "`[path value]` of the first error value on the way down `path` in `tree`,
   the value at `path` included, or nil."
  {:examples {[{:admin {:error {:type :forbidden :message "No"}}}
               [:admin :posts :drafts]]
                [[:admin] {:error {:type :forbidden :message "No"}}]
              [{:error {:type :forbidden :message "No"}} []]
                [[] {:error {:type :forbidden :message "No"}}]
              ;; one that is not on the path
              [{:admin {:error {:type :forbidden :message "No"}}} [:member]] nil
              [{:a 1} [:a :b]] nil}}
  [tree path]
  (loop [v tree
         at []
         left (seq path)]
    (cond (error-value? v) [at v]
          (nil? left) nil
          :else (let [k (first left)]
                  (recur (get v k) (conj at k) (next left))))))

(defn ^:no-doc refused
  "The error map, `{:error {:type :message :path}}`, of an error value at or
   above one of `paths` in `tree`, or nil when there is none. A path that
   cannot be read has none."
  {:examples {[{:admin {:error {:type :forbidden :message "No"}}}
               #{[:member :posts] [:admin :posts]}]
                {:error {:type :forbidden :message "No" :path [:admin]}}
              [{:admin {:error {:type :forbidden :message "No"}}}
               #{[:member :posts]}]
                nil
              [{:a 1} #{}] nil}}
  [tree paths]
  (first-refusal
    (into {} (keep (fn [p] (when-readable #(refusal-on tree p)))) paths)))

(defn- refused-beside
  "The error map of an error value in `d` where the pattern of `matcher` reads,
   or nil. For a match that failed: it stops at the first failure, which may
   come before the error value."
  {:examples {[(with-meta (fn [_] nil) {::reads (fn [] #{[:b] [:a :c]})})
               {:b 1 :a {:error {:type :forbidden :message "No"}}}]
                {:error {:type :forbidden :message "No" :path [:a]}}
              [(fn [_] nil) {:error {:type :forbidden :message "No"}}] nil}}
  [matcher d]
  (when-let [reads (::reads (meta matcher))] (refused d (when-readable reads))))

(defn- match-failed
  "The `:exception` error map for `e`, thrown while a pattern was matched. `e`
   goes to the `:on-unavailable` fn of `opts` only."
  {:examples {[{} (ex-info "secret" {})]
                {:error {:type :exception :message "Internal server error"}}
              ;; a hook that throws changes nothing
              [{:on-unavailable (fn [_ _] (throw (ex-info "log failed" {})))}
               (ex-info "secret" {})]
                {:error {:type :exception :message "Internal server error"}}}}
  [opts e]
  (report opts e (:sg.flybot.lasagna.sync/context opts))
  (error :exception "Internal server error"))

(defn- evaluate*
  "Run `matcher` on the data tree `d`. Returns `{:result vars}`, the error of
   an error value that the pattern reads at or below, or the error of what
   failed. `(to-throw e)` decides of what was thrown, on the JVM any
   `Throwable`: what it answers is thrown, unreported; nil makes `e` the
   `:exception` error."
  [matcher d to-throw {:keys [realize] :or {realize identity} :as opts}]
  (try (guard-failures "Pattern"
                       (fn []
                         (let [r (matcher (impl/vmr d))
                               failed? (impl/failure? r)]
                           (or (when failed? (refused-beside matcher d))
                               (first-refusal (met-in-match r))
                               (if failed?
                                 (error :match-failure (:reason r) (:path r))
                                 {:result (impl/restrict-vars
                                            (plain #(call-owned realize [%])
                                                   (:vars r))
                                            r)})))))
       (catch #?(:clj Throwable
                 :cljs :default)
         e
         (if-let [thrown (to-throw e)]
           (throw thrown)
           (match-failed opts e)))))

(defn ^:no-doc data-of
  "A subscriber's data is either the data itself or a no-arg function
   returning it, called on every evaluation."
  [data]
  (if (fn? data) (data) data))

(defn- evaluate-built
  "Run `matcher` on the data tree that `(build)` returns. Returns
   `{:result vars}` or an error map: `:unavailable` when the tree cannot be
   built, whatever `build` throws. `to-throw` is as for `evaluate*`."
  {:examples
     {[(:matcher (compile* '{:a ?a} {})) (fn [] {:a 1}) (constantly nil) {}]
        (partial = {:result '{a 1}})
      [(:matcher (compile* '{:a ?a} {})) (fn [] (throw (ex-info "no user" {})))
       (constantly nil) {}]
        (partial = {:error {:type :unavailable :message "Data unavailable"}})
      ;; an Error, e.g. a failed assertion, as much as an exception
      [(:matcher (compile* '{:a ?a} {}))
       (fn []
         (throw #?(:clj (AssertionError. "no user")
                   :cljs (js/Error. "no user")))) (constantly nil) {}]
        (partial = {:error {:type :unavailable :message "Data unavailable"}})}}
  [matcher build to-throw opts]
  (let [d (attempt opts
                   (:sg.flybot.lasagna.sync/context opts)
                   #(from-tree build))]
    (if (unavailable? d)
      {:error (second d)}
      (evaluate* matcher d to-throw opts))))

(defn ^:no-doc evaluate
  "Run a compiled matcher for a subscription. Returns `{:result vars}` or an
   error map. Nothing that building or reading the data throws, on the JVM any
   `Throwable`, leaves it. Only what a fn of the options, e.g. `:realize`,
   throws about the process itself, e.g. being out of memory, is thrown."
  [matcher data opts]
  ;; running a pattern runs your data source and the pattern's predicates;
  ;; a failure there is this subscription's :exception, so that it cannot
  ;; stop the other subscriptions re-run by the same notify. A tree that
  ;; cannot be built at all is :unavailable.
  (evaluate-built matcher #(data-of data) owned-failure opts))

(defn- evaluate-for-caller
  "Run `matcher` on `data` as `run` promises it to its caller: an exception that
   building the tree throws is an `:unavailable` error map. On the JVM the tree
   is built before `evaluate-built` could take what it throws for an
   unavailable tree, so that what is no `Exception`, e.g. a failed assertion,
   is thrown. So is every `process-failure?` of the match."
  {:examples
     {[(:matcher (compile* '{:a ?a} {})) {:a 1} {}] (partial = {:result '{a 1}})
      [(:matcher (compile* '{:a ?a} {})) (fn [] {:a 1}) {}]
        (partial = {:result '{a 1}})
      [(:matcher (compile* '{:a ?a} {})) (fn [] (throw (ex-info "no user" {})))
       {}]
        (partial = {:error {:type :unavailable :message "Data unavailable"}})}}
  [matcher data opts]
  (let [build #?(:clj (try (let [d (data-of data)] (fn [] d))
                           (catch Exception e (fn [] (throw e))))
                 :cljs (fn [] (data-of data)))]
    (evaluate-built matcher
                    build
                    #(or (owned-failure %) (when (process-failure? %) %))
                    opts)))

(defn run
  "Run `pattern` against `data` and return its variable bindings as plain
   data: `{:result {'x ...}}`, or `{:error {:type :message :path?}}`.

   Where the pattern reads at or below a place in `data` that holds an error
   value, the answer is that error, with the `:path` of the place, as a pull
   through `remote` refuses it: never nil, the raw error map or a match
   failure. An error value is what `collection/error` makes, or a map of
   nothing but `:error {:type keyword :message string}`. One that the pattern
   does not reach changes nothing, one inside a larger value that a variable
   binds stays in it, and any other `:error` field is data.

   A failure of compiling the pattern, with its `:schema`, or of matching it is
   always such an error, never thrown, whatever failed: e.g. an assertion in a
   predicate or in lazy data, or the stack, which a pattern with very many
   quantified items can exhaust, however flat it is, and so can a deeply nested
   schema or data. Only what is about the JVM or the thread itself, e.g. being
   out of memory, is still thrown.

   `data` can be a no-arg function returning the data. An exception it throws
   is an `:unavailable` error; on the JVM an `Error`, e.g. a failed assertion,
   is thrown to the caller.

   Options:
   - `:realize` — fn applied to every node of the result before it is made
                  plain, e.g. to turn a custom type into wire data (default
                  `identity`). Seqs, sequential values and seqable
                  collection objects then become vectors.
   - `:schema`, `:rules`, `:only` — passed to the pattern compiler.
   - `:resolve`, `:eval-fn` — symbol resolution for `:when` predicates.
     Patterns are sandboxed by default, as in `remote`: only the
     predicates in `sg.flybot.lasagna.pattern.sandbox/safe-predicates`, no code
     evaluation, and a nesting limit. Pass your own (e.g.
     `sandbox/resolver`) to allow more for trusted patterns.
   - `:on-unavailable` — fn of `[exception nil]`, called when the data or the
     match throws. The `:message` of the error does not say what was thrown.
     On the JVM, what the match throws that is no `Exception`, e.g. a failed
     assertion or stack exhaustion, comes as the cause of the exception."
  {:examples {['{:a (?a :when read-string)} {:a "1"} {:resolve nil}]
                (partial =
                         {:error
                            {:type :invalid-pattern
                             :message
                               "Predicate not allowed in sandboxed patterns"}})
              ['{:a ?a} {:a 1 :b 2}] (partial = {:result '{a 1}})
              ;; seqs become vectors so results diff positionally
              ['{:xs [?first ?rest*]} {:xs '(1 2 3)}]
                (partial = {:result '{first 1 rest [2 3]}})
              ;; data can be a function, called on every run
              ['{:a ?a} (fn [] {:a 42})] (partial = {:result '{a 42}})
              ;; :realize transforms nodes before they are made plain
              ['{:a ?a} {:a 1} {:realize #(if (number? %) (* 10 %) %)}]
                (partial = {:result '{a 10}})
              ;; patterns are sandboxed: whitelisted predicates only
              ['{:a (?a :when even?)} {:a 2}] (partial = {:result '{a 2}})}}
  ([pattern data] (run pattern data {}))
  ([pattern data opts]
   (let [{:keys [matcher] :as compiled} (compile* pattern opts)]
     (if matcher (evaluate-for-caller matcher data opts) compiled))))
