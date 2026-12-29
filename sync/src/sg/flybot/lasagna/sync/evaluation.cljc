(ns sg.flybot.lasagna.sync.evaluation
  "Run an untrusted pattern against a data tree that may fail, and answer plain data.

   Owns how a pattern is compiled (sandboxed unless the options say otherwise, with their `:schema` and rules), how a data tree is built and read, how what a pattern binds becomes plain data that can be diffed and sent, and how a failure of any of these becomes an error as data: `{:error {:type :message :path?}}`. What was thrown goes only to the `:on-unavailable` fn, never into the error.

   Knows nothing of subscriptions, versions, messages or replicas: `sg.flybot.lasagna.sync` builds those on it, and this namespace never uses that one."
  (:require [sg.flybot.lasagna.pattern.schema :as schema]
            [sg.flybot.lasagna.pattern.sandbox :as sandbox]
            [sg.flybot.lasagna.pattern.impl :as impl]
            [clojure.walk :as walk]))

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

(defn ^:no-doc from-tree
  "`(f)`, which builds or reads a data tree: a subscriber's, or the
   registry's `:source`. What it throws is rethrown tagged as the tree's
   failure, for `attempt`: a lazy tree, e.g. one querying a database as it
   is read, can fail at any read."
  [f]
  (try (f)
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (throw (if (:sg.flybot.lasagna.sync/unreadable (ex-data e))
                  e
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

(defn- guard-failures
  "`(f)`, with what it throws besides exceptions thrown as one, its cause the
   original, so that the catches here take it as any other failure: e.g. stack
   exhaustion, as the matcher nests a call per optional of a flat pattern, or a
   failed assertion in a predicate or in lazy data. The message is fixed, as a
   client may see it, and names only `what` failed, e.g. \"Pattern\". What is
   about the process or the thread, e.g. being out of memory, passes.
   ClojureScript needs nothing: `:default` catches all there."
  [what f]
  #?(:clj (try (f)
               (catch Exception e (throw e))
               (catch StackOverflowError e
                 (throw (ex-info (str what " too large") {} e)))
               (catch VirtualMachineError e (throw e))
               (catch ThreadDeath e (throw e))
               (catch Throwable e (throw (ex-info (str what " failed") {} e))))
     :cljs (f)))

(defn- report
  "Call the `:on-unavailable` fn of `opts`, when there is one. What it throws is
   dropped."
  [opts e context]
  (when-let [f (:on-unavailable opts)]
    (try (guard-failures "Hook" (fn [] (f e context)))
         (catch #?(:clj Exception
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

(defn- compile-opts
  "The pattern compiler's options from `opts`, over the sandbox's. A `:resolve`
   or `:eval-fn` that is nil or false counts as not given, so the sandbox's own
   stays in force for it."
  [opts]
  (merge sandbox/opts
         (cond-> (select-keys opts compile-opt-keys)
           (not (:resolve opts)) (dissoc :resolve)
           (not (:eval-fn opts)) (dissoc :eval-fn))))

(defn ^:no-doc compile*
  "Compile `pattern`, sandboxed unless `opts` give their own `:resolve` /
   `:eval-fn` (nil or false is not giving one). Returns `{:matcher f}`, an
   `:invalid-schema` error map when the `:schema` of `opts` is no schema or
   cannot be checked, or an `:invalid-pattern` one, however compiling fails
   (see `guard-failures`)."
  [pattern opts]
  (or (schema-error (:schema opts))
      ;; a client's pattern is untrusted input: however it fails to compile, it
      ;; is that subscription's :invalid-pattern, refused without harm
      (try (guard-failures "Pattern"
                           (fn []
                             (sandbox/check-depth! pattern)
                             (let [m (impl/compile-pattern pattern
                                                           (compile-opts opts))]
                               (if-let [f (impl/compile-failure m)]
                                 (error :invalid-pattern (:reason f))
                                 {:matcher m}))))
           (catch #?(:clj Exception
                     :cljs :default)
             e
             (error :invalid-pattern (ex-message* e))))))

^:rct/test
(comment
  (= (run '{:a (?a :when read-string)} {:a "1"} {:resolve nil})
     {:error {:type :invalid-pattern
              :message "Predicate not allowed in sandboxed patterns"}})
  ;=> true
  (= (get-in (run '{:a (?a :when small?)}
                  {:a 3}
                  {:resolve (sandbox/resolver (assoc sandbox/safe-predicates
                                                'small? (fn [x] (< x 10))))
                   :eval-fn nil})
             [:result 'a])
     3)
  ;=> true
  (= (get-in (run '{:xs ?xs}
                  {:xs (reify
                         clojure.lang.Seqable
                           (seq [_] (list {:id 1 :pw "pw"})))}
                  {:schema {:xs (schema/seq-of {:id :number})} :resolve nil})
             [:result 'xs])
     [{:id 1}])
  ;=> true
)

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

(defn- evaluate*
  [matcher d {:keys [realize] :or {realize identity} :as opts}]
  (try (guard-failures
         "Pattern"
         (fn []
           (let [r (matcher (impl/vmr d))]
             (if (impl/failure? r)
               (error :match-failure (:reason r) (:path r))
               {:result (impl/restrict-vars (plain realize (:vars r)) r)}))))
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (report opts e (:sg.flybot.lasagna.sync/context opts))
         (error :exception "Internal server error"))))

(defn ^:no-doc data-of
  "A subscriber's data is either the data itself or a no-arg function
   returning it, called on every evaluation."
  [data]
  (if (fn? data) (data) data))

(defn ^:no-doc evaluate
  "Run a compiled matcher. Returns `{:result vars}` or an error map."
  [matcher data opts]
  ;; running a pattern runs your data source and the pattern's predicates;
  ;; a failure there is this subscription's :exception, so that it cannot
  ;; stop the other subscriptions re-run by the same notify. A tree that
  ;; cannot be built at all is :unavailable.
  (let [d (attempt opts
                   (:sg.flybot.lasagna.sync/context opts)
                   #(from-tree (fn [] (data-of data))))]
    (if (unavailable? d) {:error (second d)} (evaluate* matcher d opts))))

(defn run
  "Run `pattern` against `data` and return its variable bindings as plain
   data: `{:result {'x ...}}`, or `{:error {:type :message :path?}}`.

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
  ([pattern data] (run pattern data {}))
  ([pattern data opts]
   (let [{:keys [matcher] :as compiled} (compile* pattern opts)]
     (if matcher (evaluate matcher data opts) compiled))))

^:rct/test
(comment
  (run '{:a ?a} {:a 1 :b 2}) ;=> {:result '{a 1}}
  ;; seqs become vectors so results diff positionally
  (run '{:xs [?first ?rest*]} {:xs '(1 2 3)}) ;=> {:result '{first 1 rest [2 3]}}
  ;; data can be a function, called on every run
  (run '{:a ?a} (fn [] {:a 42})) ;=> {:result '{a 42}}
  ;; seqable collection objects become vectors too
  (run '{:xs ?xs}
       {:xs (reify
              clojure.lang.Seqable
                (seq [_] (list 1 2)))})
  ;=> {:result '{xs [1 2]}}
  ;; and show only what a schema declares
  (run '{:xs ?xs}
       {:xs (reify
              clojure.lang.Seqable
                (seq [_] (list {:id 1 :pw "pw"})))}
       {:schema {:xs (schema/seq-of {:id :number})}})
  ;=> {:result '{xs [{:id 1}]}}
  ;; :realize transforms nodes before they are made plain
  (run '{:a ?a} {:a 1} {:realize #(if (number? %) (* 10 %) %)}) ;=> {:result '{a 10}}
  ;; patterns are sandboxed: whitelisted predicates only
  (run '{:a (?a :when even?)} {:a 2}) ;=> {:result '{a 2}}
  (-> (run '{:a (?a :when slurp)} {:a "/etc/passwd"})
      :error
      :type) ;=> :invalid-pattern
  (-> (run (reduce (fn [p _] {:a p}) '?x (range 101)) {})
      :error
      :message) ;=> "Pattern too deeply nested"
  ;; failures are data
  (-> (run '{:a {:b ?b}} {:a 1})
      :error
      :type) ;=> :match-failure
  (-> (run '{:a (? :nope)} {})
      :error
      :type) ;=> :invalid-pattern
  ;; a wrong :schema is not the fault of the pattern
  (-> (run '{:a ?a} {:a 1} {:schema [:map [:a :int]]})
      :error) ;=>> {:type :invalid-schema :message #"Not a schema.*"}
  ;; data that cannot be built is unavailable, never empty, and data can also
  ;; throw in the match: only the hook gets the exception
  (let [seen (atom [])
        boom (fn [] (throw (ex-info "boom" {})))]
    [(mapv #(:error (run '{:a [?a]}
                         %
                         {:on-unavailable (fn [e context]
                                            (swap! seen conj
                                              [(ex-message e) context]))}))
       [boom {:a (map (fn [_] (boom)) [1])}]) @seen])
  ;=>
  [[{:type :unavailable :message "Data unavailable"}
    {:type :exception :message "Internal server error"}]
   [["boom" nil] ["boom" nil]]])

^:rct/test
(comment
  (= (let [r (try (run '{:xs [?a ?b]}
                       {:xs (map (fn [x] (assert (pos? x)) x) [1 -2])})
                  (catch Throwable t [:thrown (.getName (class t))]))]
       (and (map? r)
            (not (contains? r :result))
            (keyword? (get-in r [:error :type]))
            (string? (get-in r [:error :message]))))
     true)
  ;=> true
  (= (let [s (nth (iterate (fn [s] {:a s}) :any) 20000)
           r (try (run '{:a ?a} {:a 1} {:schema s})
                  (catch Throwable t [:thrown (.getName (class t))]))]
       (and (map? r)
            (or (contains? r :result)
                (and (keyword? (get-in r [:error :type]))
                     (string? (get-in r [:error :message]))))))
     true)
  ;=> true
  (= (let [r (try (run '{:a (?a :when small?)}
                       {:a "x"}
                       {:resolve
                          (sandbox/resolver
                            (assoc sandbox/safe-predicates
                              'small? (fn [x] {:pre [(number? x)]} (< x 10))))})
                  (catch Throwable t [:thrown (.getName (class t))]))]
       (and (map? r)
            (not (contains? r :result))
            (keyword? (get-in r [:error :type]))
            (string? (get-in r [:error :message]))))
     true)
  ;=> true
)
