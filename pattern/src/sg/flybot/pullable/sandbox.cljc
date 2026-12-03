(ns sg.flybot.pullable.sandbox
  "Compile options for patterns that come from untrusted sources, such as a
   client sending a pattern over the wire.

   Symbols in `:when` predicates normally resolve through SCI or
   `clojure.core/resolve`, and function forms are evaluated. A pattern from an
   untrusted source must not be able to do either. The sandbox allows only a
   whitelist of side-effect-free predicates and refuses all code evaluation:

   ```clojure
   (compile-pattern untrusted-pattern (merge opts sandbox/opts))
   ```

   Extend the whitelist with `resolver`:

   ```clojure
   {:resolve (resolver (assoc safe-predicates 'my-pred? my-pred?))
    :eval-fn safe-eval}
   ```

   `check-depth!` guards against deeply nested patterns that would exhaust
   the stack.")

(def safe-predicates
  "Whitelisted predicates for sandboxed patterns: type and value checks only,
   no side effects, no I/O."
  {'string?   string?
   'number?   number?
   'integer?  integer?
   'float?    float?
   'keyword?  keyword?
   'symbol?   symbol?
   'ident?    ident?
   'map?      map?
   'vector?   vector?
   'list?     list?
   'set?      set?
   'seq?      seq?
   'coll?     coll?
   'nil?      nil?
   'some?     some?
   'true?     true?
   'false?    false?
   'boolean?  boolean?
   'empty?    empty?
   'pos?      pos?
   'neg?      neg?
   'zero?     zero?
   'even?     even?
   'odd?      odd?
   'pos-int?  pos-int?
   'neg-int?  neg-int?
   'nat-int?  nat-int?
   'uuid?     uuid?
   'inst?     inst?})

(defn resolver
  "A `:resolve` function that allows only the symbols in `allowed`, a map of
   symbol to value, and throws for anything else."
  [allowed]
  (fn [sym]
    (or (get allowed sym)
        (throw (ex-info "Predicate not allowed in sandboxed patterns"
                        {:symbol  sym
                         :allowed (keys allowed)})))))

(def safe-resolve
  "`:resolve` function allowing only `safe-predicates`."
  (resolver safe-predicates))

(defn safe-eval
  "`:eval-fn` that refuses to evaluate any form."
  [form]
  (throw (ex-info "Code evaluation not allowed in sandboxed patterns"
                  {:form form})))

(def opts
  "Compile options that sandbox a pattern: merge into the options passed to
   `compile-pattern`."
  {:resolve safe-resolve
   :eval-fn safe-eval})

(def max-depth
  "Default maximum nesting depth for `check-depth!`."
  100)

(defn depth
  "Nesting depth of a pattern."
  [pattern]
  (cond
    (map? pattern)        (inc (reduce max 0 (map depth (vals pattern))))
    (sequential? pattern) (inc (reduce max 0 (map depth pattern)))
    :else                 0))

(defn check-depth!
  "Throw when `pattern` is nested deeper than `limit` (default `max-depth`).
   Returns the pattern."
  ([pattern]
   (check-depth! pattern max-depth))
  ([pattern limit]
   (let [d (depth pattern)]
     (when (> d limit)
       (throw (ex-info "Pattern too deeply nested"
                       {:depth d :max-depth limit})))
     pattern)))

^:rct/test
(comment
  ((:resolve opts) 'string?) ;=>> fn?
  (try ((:resolve opts) 'slurp) (catch Exception e (:symbol (ex-data e)))) ;=> 'slurp
  (try ((:eval-fn opts) '(fn [x] x)) (catch Exception e (:form (ex-data e)))) ;=> '(fn [x] x)

  ;; extend the whitelist
  (((resolver (assoc safe-predicates 'big? #(> % 100))) 'big?) 101) ;=> true

  (depth '{:a {:b [?x]}}) ;=> 3
  (check-depth! '{:a ?a}) ;=> '{:a ?a}
  (try (check-depth! '{:a {:b ?b}} 1) (catch Exception e (ex-data e))) ;=> {:depth 2 :max-depth 1}
  )
