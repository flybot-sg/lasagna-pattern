(ns sg.flybot.lasagna.pattern.sandbox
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
   the stack, and `max-steps` limits the work of one match.")

(def safe-predicates
  "Whitelisted predicates for sandboxed patterns: type and value checks only,
   no side effects, no I/O. Each takes any value, as whoever sends a pattern
   does not know the data: `pos?` of a string is false."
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
   'empty?    #(and (seqable? %) (empty? %))
   'pos?      #(and (number? %) (pos? %))
   'neg?      #(and (number? %) (neg? %))
   'zero?     #(and (number? %) (zero? %))
   'even?     #(and (integer? %) (even? %))
   'odd?      #(and (integer? %) (odd? %))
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

(def max-steps
  "The `:max-steps` of `opts`."
  1000000)

(def opts
  "Compile options that sandbox a pattern: merge into the options passed to
   `compile-pattern`."
  {:resolve safe-resolve
   :eval-fn safe-eval
   :max-steps max-steps})

(def max-depth
  "Default maximum nesting depth for `check-depth!`."
  100)

(defn too-deep?
  "Whether `pattern`, its map keys included, is nested deeper than `limit`
   (default `max-depth`). Looks no deeper than `limit`. Judges nesting alone: a
   flat pattern is not too deep, whatever its length, though matching a very
   long one can still exhaust the stack."
  ([pattern] (too-deep? pattern max-depth))
  ([pattern limit]
   (and (coll? pattern)
        (or (<= limit 0)
            (boolean
              (some #(too-deep? % (dec limit))
                    (if (map? pattern) (mapcat identity pattern) pattern)))))))

(defn check-depth!
  "Throw when `pattern` is nested deeper than `limit` (default `max-depth`), as
   `too-deep?` judges it: by nesting alone, never by length. Returns the
   pattern."
  ([pattern] (check-depth! pattern max-depth))
  ([pattern limit]
   (when (too-deep? pattern limit)
     (throw (ex-info "Pattern too deeply nested" {:max-depth limit})))
   pattern))

^:rct/test
(comment
  ((:resolve opts) 'string?) ;=>> fn?
  ((:resolve opts) 'slurp) ;throws=>> #:error{:data {:symbol 'slurp}}
  ((:eval-fn opts) '(fn [x] x)) ;throws=>> #:error{:data {:form '(fn [x] x)}}

  ;; extend the whitelist
  (((resolver (assoc safe-predicates 'big? #(> % 100))) 'big?) 101) ;=> true

  ;; any predicate takes any value
  (into {} (for [v [nil 0 1 -1.5 "" "a" :k 'x [] {:a 1} #{} inc]]
             [v (set (for [[sym pred] safe-predicates :when (pred v)] sym))]))
  ;=>> {0 '#{number? integer? some? zero? even? nat-int?} "" '#{string? some? empty?} nil '#{nil? empty?}}

  (check-depth! '{:a ?a}) ;=> '{:a ?a}
  (check-depth! '{:a {:b ?b}} 1) ;throws=>> #:error{:data {:max-depth 1}}

  ;; at the limit, over it, and over it in a key
  (map #(too-deep? % 2) '[{:a [?x]} {:a [[?x]]} {[[1]] ?x}]) ;=> [false true true]
  )
