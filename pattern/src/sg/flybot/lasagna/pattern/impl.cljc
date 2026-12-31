(ns ^:no-doc sg.flybot.lasagna.pattern.impl
  "Core pattern matching engine.

   This namespace provides the pattern matching implementation:
   - Match result types (ValMatchResult, MatchFailure)
   - Matcher primitives (mpred, mval, mmap, mseq, mor, etc.)
   - Pattern DSL and compilation (core->matcher, defmatcher)"
  (:require
   [clojure.walk :as walk]
   [clojure.zip :as zip]
   [sg.flybot.lasagna.pattern.schema :as schema]
   [sg.flybot.lasagna.pattern.util :refer [contains-variables? regex? vars-> variable?]])
  #?(:cljs (:require-macros [sg.flybot.lasagna.pattern.impl])))

;;=============================================================================
;; SECTION 1: Match Result Types
;;=============================================================================

;;# Matcher and Match Result
;;
;; A matcher is a function that takes a match result (mr) and returns an mr,
;; or a MatchFailure if not matching.
;;
;; A match result contains `:val` (the current value) and `:vars` (a map of
;; variable bindings accumulated during matching).
;;
;;## Terminology
;;
;; | Abbrev | Meaning                    | Description                                    |
;; |--------|----------------------------|------------------------------------------------|
;; | mr     | match result               | ValMatchResult or MatchFailure                 |
;; | vmr    | ValMatchResult constructor | Creates a ValMatchResult with :val and :vars   |
;; | zmr    | zipper match result        | An mr where :val is a zipper (sequence matchers)|
;;
;;## Naming Conventions
;;
;; | Prefix | Category                   | Examples                                       |
;; |--------|----------------------------|------------------------------------------------|
;; | m-     | matcher constructors       | mpred, mval, mmap, mseq, mor, mvar, mchain     |
;; | mz-    | zipper sub-matchers        | mzone, mzrepeat, mzfilter, mzfirst, mzoption   |
;; | -rule  | pattern compilation rules  | core-rule                                      |

(defprotocol IMatchResult
  (-fapply [mr f]
    "apply `f` to `mr` with the argument of current mr, returns a mr of the result as `:val` of the mr")
  (-bind [mr sym v]
    "bind symbol `sym` with `v` in the result"))

;;## Match Failure
;;
;; A MatchFailure represents a failed match with diagnostic information.
;; - reason: Human-readable failure message
;; - matcher-type: Keyword identifying the matcher (e.g., :pred, :map), or
;;   :schema (a key the schema does not declare), :pattern (a pattern that
;;   does not compile) or :opaque (a test met the opaque value in :value)
;; - path: Vector of keys/indices showing location in data
;; - value: The value that failed to match
;; - depth: Integer tracking match progress (for "best failure" selection)

(defrecord MatchFailure [reason matcher-type path value depth])

(defn failure?
  "Returns true if x is a MatchFailure."
  [x]
  (instance? MatchFailure x))

(extend-type MatchFailure
  IMatchResult
  (-fapply [this _f] this)
  (-bind [this _sym _v] this))

^:rct/test
(comment
  ;; a failure passes through -fapply and -bind unchanged
  [(-fapply (fail "r" :t 1) (fn [_] 999)) (-bind (fail "r" :t 1) 'x 2)]
  ;=>> [{:reason "r"} {:reason "r"}]
  )

(defn fail
  "Create a failure with given reason, matcher type, and value"
  ([reason mt value]
   (MatchFailure. reason mt [] value 0))
  ([reason mt value path depth]
   (MatchFailure. reason mt path value depth)))

(defn deeper-failure
  "Return the failure with greater depth (got further before failing)"
  [f1 f2]
  (cond
    (nil? f1) f2
    (nil? f2) f1
    (> (:depth f1) (:depth f2)) f1
    :else f2))

^:rct/test
(comment
  ;; the failure that got further, the other one when one is nil
  (map #(:reason (apply deeper-failure %))
       [[nil (fail "b" :t 0)] [(fail "a" :t 0) nil]
        [(fail "a" :t 0 [] 2) (fail "b" :t 0 [] 1)] [(fail "a" :t 0 [] 1) (fail "b" :t 0 [] 2)]])
  ;=> ["b" "a" "a" "b"]
  )

(defn nest-failure
  "Add path segment and increment depth for nested matching"
  [failure segment]
  (-> failure
      (update :path #(into [segment] %))
      (update :depth inc)))

^:rct/test
(comment
  (nest-failure (fail "r" :t 1 [:inner] 1) :outer) ;=>> {:path [:outer :inner] :depth 2}
  )

(deftype Unknown [v])

(defn unknown?
  "True when `x` is the Unknown a variable binds under an opaque value."
  [x]
  (instance? Unknown x))

(defn- opaque-failure
  "The failure of a test of `v`, an opaque value."
  [v]
  (fail "a test met an opaque value" :opaque v))

(defrecord ValMatchResult [val vars opaque failures]
  IMatchResult
  (-fapply [this f]
    (let [v (f this)]
      (if (failure? v)
        v
        (ValMatchResult. v vars opaque failures))))
  (-bind [this sym v]
    (cond
      ;; new binding
      (not (contains? vars sym))
      (ValMatchResult. val (assoc vars sym v) opaque failures)
      ;; unification succeeds - same value
      (= (get vars sym) v)
      this
      (or (unknown? (get vars sym)) (unknown? v))
      (opaque-failure (.-v ^Unknown (if (unknown? v) v (get vars sym))))
      ;; the values differ only in what a schema does not declare
      (schema/same-declared? (find vars sym) [sym v])
      this
      ;; unification fails - conflicting values
      :else
      (fail (str "binding conflict for '" sym "'") :bind val))))

^:rct/test
(comment
  ;; -fapply puts the result of f in :val, or returns the failure f returns
  [(-fapply (vmr 3) (fn [{:keys [val]}] (inc val))) (-fapply (vmr 3) (fn [_] (fail "r" :t 3)))]
  ;=>> [{:val 4} failure?]

  ;; -bind adds a binding, keeps an equal one, and fails on a conflict
  (map #(-bind (vmr 3 {'a 4}) %1 %2) '[b a a] [5 4 5])
  ;=>> [{:vars {'a 4 'b 5}} {:vars {'a 4}} {:reason "binding conflict for 'a'"}]

  ;; and with :opaque when either value is an Unknown
  (map #(:matcher-type (-bind (vmr 3 {'a %1}) 'a %2)) [(->Unknown :e) 4] [4 (->Unknown :e)])
  ;=> [:opaque :opaque]
  )

(defn vapply
  "apply `f` to a `mr`'s `:val`"
  [mr f]
  (-fapply mr (comp f :val)))

^:rct/test
(comment
  (vapply (vmr 3) inc) ;=>> {:val 4}
  )

(defn vmr
  "returns a mr with `val` and `vars`"
  ([val]
   (vmr val {}))
  ([val vars]
   (ValMatchResult. val vars nil nil)))

(defn merge-vars
  "Merge the variables and opaque values of `other` into `mr`, enforcing
   unification. Returns MatchFailure if same variable has conflicting values."
  [mr other]
  ;; a direct call of -bind: as a value, a protocol fn dispatches slower
  (let [r (reduce-kv (fn [acc sym v] (-bind acc sym v)) mr (:vars other))]
    (if-let [o (when-not (failure? r) (:opaque other))]
      (update r :opaque merge o)
      r)))

^:rct/test
(comment
  (merge-vars (vmr 1 {'a 1}) (vmr 2 {'b 2})) ;=>> {:val 1 :vars {'a 1 'b 2}}

  ;; other holds no vars
  (merge-vars (vmr 1 {'a 1}) (vmr 2 nil)) ;=>> {:val 1 :vars {'a 1}}

  ;; and the opaque values of other
  (:opaque (merge-vars (assoc (vmr 1) :opaque {[:a] 1}) (assoc (vmr 2) :opaque {[:b] 2})))
  ;=> {[:a] 1 [:b] 2}
  )

(defn- nest-opaque
  "`result` with key or index `k` before the path of each of its opaque
   values."
  [result k]
  (cond-> result
    ;; not update-keys: MAGIC runs Clojure 1.10
    (:opaque result) (update :opaque (fn [o] (into {} (map (fn [[p v]] [(into [k] p) v])) o)))))

(defn- without-opaque
  "`mr` with no opaque values. Not dissoc: on a record field it returns a
   plain map."
  [mr]
  (cond-> mr (:opaque mr) (assoc :opaque nil)))

(defn- restore-opaque
  "`result`, of a match run without its opaque values, with `opaque` merged
   back in."
  [result opaque]
  (if (or (nil? opaque) (failure? result))
    result
    (update result :opaque #(merge opaque %))))

(defn- unknown-or
  "An Unknown of the first value in `opaque`, else `v`."
  [opaque v]
  (if-let [e (first opaque)] (->Unknown (val e)) v))

(defn- bind-or-unknown
  "`result`, of a match run without its opaque values, with `sym` bound to
   `v`, or to an Unknown when the match met one, and `opaque` merged back in."
  [result opaque sym v]
  (restore-opaque (-bind result sym (unknown-or (:opaque result) v)) opaque))

;;=============================================================================
;; SECTION 2: Matcher Primitives
;;=============================================================================

;;## Implementation of matchers
;;
;; A matcher is a function that takes a mr and returns a mr,
;; or a MatchFailure if not matching.

(def ^:private ^:dynamic *opaque*
  "(fn [v]) set by the :opaque option of compile-pattern."
  nil)

(def ^:private zipper-matcher-types
  "The types of the sub-matchers whose :val is a zipper, not a value."
  #{:subseq :collect})

(defn- finish
  "The result of `step`: a result, or a suspension {::run (fn [] step), ::then
   (fn [result] step)}. What is still to do is kept in a list, not on the
   stack."
  [step]
  (loop [step step
         thens ()]
    (if-let [run (::run step)]
      (recur (run) (conj thens (::then step)))
      (if-let [f (peek thens)]
        (recur (f step) (pop thens))
        step))))

(defn matcher
  "Create a matcher function with metadata tracking its type. `::under` names
   the matchers it runs, `::binds` a symbol it binds, and `::tests?` that it
   tests the value. `::suspends?` tells that `f` returns a step, see `finish`.
   A matcher of a value made while `*opaque*` is bound does
   not run on a value `*opaque*` flags. It fails with :opaque when it or a
   matcher under it tests. Else it binds an Unknown to each variable under
   it and records the value in :opaque at path []."
  [mt f & {::keys [under binds suspends?] :as other}]
  (let [tests? (boolean (or (::tests? other) (some (comp ::tests? meta) under)))
        ;; adds to the larger set, so that a long run shares its sets
        syms (reduce (fn [a b]
                       (if (< (count a) (count b)) (into b a) (into a b)))
               (if binds #{binds} #{})
               (map (comp ::vars meta) under))
        run (if-let [opaque (when-not (zipper-matcher-types mt) *opaque*)]
              (fn [mr]
                (let [v (:val mr)]
                  (cond (not (opaque v)) (f mr)
                        tests? (opaque-failure v)
                        :else (reduce #(-bind %1 %2 (->Unknown v))
                                (update mr :opaque assoc [] v)
                                syms))))
              f)]
    (with-meta (if suspends? (comp finish run) run)
      (cond-> (-> other
                  (dissoc ::under ::binds ::suspends?)
                  (assoc ::matcher-type mt
                         ::tests? tests?
                         ::vars syms))
        suspends? (assoc ::start run)))))

^:rct/test
(comment
  ;; made while *opaque* is bound, fails a test of a value it flags
  (map (binding [*opaque* #{:e}] (mvar 'a (mval 1))) [(vmr :e) (vmr 1)])
  ;=>> [{:matcher-type :opaque :value :e} {:vars {'a 1}}]

  ;; and binds an Unknown to each variable under it
  (let [r ((binding [*opaque* #{:e}] (mmap {:a (mvar 'a wildcard) :b (mvar 'b wildcard)})) (vmr :e))]
    [(:opaque r) (map unknown? (vals (:vars r)))])
  ;=> [{[] :e} [true true]]

  ;; a sub-matcher does not check its zipper, a vector here
  ((binding [*opaque* vector?] (mseq [(mzone (mval 1)) mterm])) (vmr '(1)))
  ;=>> {:val '(1)}
  )

(defn matcher-type
  "Get the matcher type from a matcher's metadata"
  [x]
  (some-> x meta ::matcher-type))

(defn- value-matcher?
  "Whether `x` matches a value, not a part of a sequence as (? :one ...) does."
  [x]
  (boolean (when-let [t (matcher-type x)] (not (zipper-matcher-types t)))))

(defn- value-fn?
  "Whether `x` is a function to call on a value: no matcher, and no symbol,
   which would look itself up."
  [x]
  (and (ifn? x) (not (symbol? x)) (not (matcher-type x))))

^:rct/test
(comment
  (map value-matcher? [wildcard mterm inc]) ;=> [true false false]
  (map value-fn? [inc :k 'inc wildcard]) ;=> [true true false false]
  )

(defn mpred
  "a matcher if `pred` on mr's `:val` success"
  [pred]
  (matcher :pred
           (fn [{:keys [val] :as mr}]
             (if (pred val)
               mr
               (fail "Predicate fail" :val val)))
           ::tests? true))

^:rct/test
(comment
  (map (mpred even?) [(vmr 4) (vmr 3)]) ;=>> [{:val 4} {:reason "Predicate fail"}]
  )

(defn mval
  "a matcher that succeeds when mr's value equals v"
  [v]
  (mpred #(= % v)))

^:rct/test
(comment
  (map (mval 3) [(vmr 3) (vmr 5)]) ;=>> [{:val 3} failure?]
  )

(def wildcard
  "A matcher that matches anything"
  (matcher :wildcard identity))

(defn msub
  "substitute mr's `:val` with `f` applies to it"
  [f]
  (matcher :sub #(vapply % f)))

^:rct/test
(comment
  ((msub inc) (vmr 3)) ;=>> {:val 4}
  )

(defn mf
  "A matcher that applies `f` to the full match result (not just :val).
   `f` receives the mr and its return value becomes the new :val.
   Use msub when you only need to transform :val."
  [f]
  (matcher :f #(-fapply % f)))

^:rct/test
(comment
  ((mf (fn [{:keys [vars val]}] (+ val (vars 'a)))) (vmr 3 {'a 2})) ;=>> {:val 5}
  )

(defn mvar
  "bind a `child` matcher's `:val` to a `sym`, or an Unknown when `child` met
   an opaque value"
  [sym child]
  (matcher :var
           (fn [mr]
             (let [mr' (child (without-opaque mr))]
               (if (failure? mr')
                 mr'
                 (bind-or-unknown mr' (:opaque mr) sym (:val mr')))))
           ::child-type (matcher-type child)
           ::under [child]
           ::binds sym))

^:rct/test
(comment
  (map (mvar 'a (mpred even?)) [(vmr 4) (vmr 3)]) ;=>> [{:val 4 :vars {'a 4}} failure?]

  ;; binds an Unknown when its child met an opaque value, not one met before
  (map #(update (:vars %) 'a unknown?)
       (map (binding [*opaque* #{:e}] (mvar 'a (mmap {:b (mmap {})})))
            [(assoc (vmr {:b {}}) :opaque {[:x] :e}) (assoc (vmr {:b :e}) :opaque {[:x] :e})]))
  ;=> '[{a false} {a true}]
  )

(defn- start
  "Run matcher `m` on `mr` up to its first suspension: a step, as `finish`
   takes it."
  [m mr]
  ((::start (meta m) m) mr))

;;## Alternatives
(defn- first-match
  "[i result] of the first of `matchers` that matches `mr` and meets no
   opaque value, else of the first that matches. Else [nil failure], the
   first :opaque failure or else the deepest one, nil when there is no
   matcher. Each matcher runs on `mr` without its opaque values.
   With `i` and what the matchers before it gave, the step from there on, for
   an `mr` without opaque values."
  ([matchers mr]
   (finish (first-match matchers (without-opaque mr) 0 nil nil nil)))
  ([matchers mr i opaque-match opaque-fail best-fail]
   (if (< i (count matchers))
     ;; suspends for each matcher, as there may be many
     {::run #(start (nth matchers i) mr)
      ::then
        (fn [result]
          (let [more (partial first-match matchers mr (inc i))]
            (cond (= :opaque (:matcher-type result))
                    (more opaque-match (or opaque-fail result) best-fail)
                  (failure? result) (more opaque-match
                                          opaque-fail
                                          (deeper-failure best-fail result))
                  (:opaque result)
                    (more (or opaque-match [i result]) opaque-fail best-fail)
                  :else [i result])))}
     (or opaque-match [nil (or opaque-fail best-fail)]))))

^:rct/test
(comment
  ;; a match that met no opaque value, else the first match, else none
  (let [ms (binding [*opaque* #{:e}] [(mmap {:a (mmap {})}) (mmap {:b (mmap {})})])]
    (map #(first (first-match ms (vmr %))) [{:a :e :b {}} {:a :e :b :e} {}]))
  ;=> [1 0 nil]

  ;; the :opaque of the result holds only what its matcher met
  (let [[i r] (first-match [(binding [*opaque* #{:e}] (mmap {:a (mmap {})}))]
                           (assoc (vmr {:a :e}) :opaque {[:x] 1}))]
    [i (:opaque r)])
  ;=> [0 {[:a] :e}]

  ;; with no match, a test of an opaque value over another failure
  (let [ms (binding [*opaque* #{:e}] [(mmap {:b (mval 1)}) (mmap {:a (mval 1)})])]
    (:matcher-type (second (first-match ms (vmr {:a :e :b 2})))))
  ;=> :opaque
  )

(defn mor
  "a matcher tests `matchers` and returns the result first-match picks.
   Returns identity matcher if `matchers` is empty or nil."
  [matchers]
  (if (seq matchers)
    (let [matchers (vec matchers)]
      (matcher
        :or (fn [mr]
              {::run #(first-match matchers (without-opaque mr) 0 nil nil nil)
               ::then (fn [[_ result]] (restore-opaque result (:opaque mr)))})
        ::under matchers
        ::suspends? true))
    identity))

^:rct/test
(comment
  ;; the first success, or a failure when none succeeds
  (map (mor [(mpred neg?) (mpred even?)]) [(vmr -1) (vmr 2) (vmr 3)])
  ;=>> [{:val -1} {:val 2} failure?]

  ;; keeps the :opaque of mr
  (:opaque ((binding [*opaque* #{:e}] (mor [(mmap {:a (mmap {})})]))
            (assoc (vmr {:a :e}) :opaque {[:x] 1})))
  ;=> {[:x] 1 [:a] :e}

  ;; no matchers: the mr unchanged
  ((mor nil) (vmr 42)) ;=>> {:val 42}
  )

(defn mcase
  "a matcher tests `kv-matchers`, a key to a matcher, as mor tests its
   matchers, and binds to `sym` the key of the one it takes"
  [kv-matchers sym]
  (let [ks (vec (take-nth 2 kv-matchers))
        ms (vec (take-nth 2 (rest kv-matchers)))]
    (matcher :case
             (fn [mr]
               (let [[i result] (first-match ms mr)]
                 (if i
                   (restore-opaque (cond-> result sym (-bind sym (ks i))) (:opaque mr))
                   (or result (fail "no matchers matched" :case (:val mr))))))
             ::under ms
             ::binds sym)))

^:rct/test
(comment
  ;; binds the key of the first success to sym, or fails when none succeeds
  (map (mcase [:neg (mpred neg?) :even (mpred even?)] 'k) [(vmr -1) (vmr 2) (vmr 3)])
  ;=>> [{:vars {'k :neg}} {:vars {'k :even}} failure?]

  ;; without sym, binds nothing
  (:vars ((mcase [:neg (mpred neg?)] nil) (vmr -1))) ;=> {}
  )

(defn mnot
  "a matcher that succeeds when `child` fails, and fails when `child`
   succeeds. Fails with :opaque when `child` fails with :opaque or meets an
   opaque value."
  [child]
  (matcher :not
           (fn [mr]
             (let [result (child (without-opaque mr))]
               (cond
                 (= :opaque (:matcher-type result)) result
                 (failure? result) mr
                 (:opaque result) (let [[path v] (first (:opaque result))] (assoc (opaque-failure v) :path path))
                 :else (fail "negation failed: child matcher succeeded" :not (:val mr)))))
           ::tests? true))

^:rct/test
(comment
  (map (mnot (mval 3)) [(vmr 4) (vmr 3)]) ;=>> [{:val 4} failure?]

  ;; fails with :opaque when child tests an opaque value, or meets one
  ((binding [*opaque* #{:e}] (mnot (mmap {:a (mval 1)}))) (vmr {:a :e}))
  ;=>> {:matcher-type :opaque}
  ((binding [*opaque* #{:e}] (mnot (mmap {:a (mmap {})}))) (vmr {:a :e}))
  ;=>> {:matcher-type :opaque :path [:a]}
  )

;;## Map matcher

(defn mmap
  "A matcher that matches on `matcher-map`, a map of keys to matchers.
   Supports maps and ILookup implementations (for lazy data sources).
   For maps: preserves unmatched keys in :val (passthrough semantics).
   For ILookup: returns only matched keys (can't enumerate all keys)."
  [matcher-map]
  (matcher :map
           (fn [mr]
             (let [m (:val mr)]
               (if-not #?(:cljs (satisfies? ILookup m)
                          :default (instance? clojure.lang.ILookup m))
                 (fail (str "expected map, got " (pr-str (type m))) :map m)
                 (reduce
                  (fn [mr' [k mch]]
                    (let [result (mch (vmr (get m k)))
                          merged (if (failure? result)
                                   result
                                   (merge-vars (update mr' :val assoc k (:val result)) (nest-opaque result k)))]
                      (if (failure? merged)
                        (reduced (nest-failure merged k))
                        merged)))
                  ;; For maps: preserve unmatched keys (passthrough)
                  ;; For ILookup: start with empty map (can't enumerate)
                  (if (map? m) mr (assoc mr :val {}))
                  matcher-map))))
           ::under (vals matcher-map)))

^:rct/test
(comment
  ;; on a map, keeps the keys it does not match
  ((mmap {:a (mvar 'a (mval 4))}) (vmr {:a 4 :b 0})) ;=>> {:val {:a 4 :b 0} :vars {'a 4}}

  ;; on an ILookup, holds only the keys it matched
  (:val ((mmap {:a wildcard})
         (vmr (reify clojure.lang.ILookup
                (valAt [_ k] (get {:a 1 :b 2} k))
                (valAt [_ k nf] (get {:a 1 :b 2} k nf))))))
  ;=> {:a 1}

  ;; a key that fails gives a failure at its path
  ((mmap {:a (mval 4)}) (vmr {:a 3})) ;=>> {:path [:a]}

  ;; fails on what is neither a map nor an ILookup, naming its type
  ((mmap {:a wildcard}) (vmr nil)) ;=>> {:reason "expected map, got nil"}
  )

;;## Sequence matchers
;;
;;The key function is `mseq` which contains sub-matchers, these sub-matchers
;;use clojure.zip's zipper as the `:val` of the mr, the convention is `zmr`,
;;The name convention for this kind of sub-matchers starting from `mz`, rather than `m`

(defn zipper?
  "Check if x is a valid clojure.zip zipper structure.
   Zippers are vectors of [node meta] where meta is nil, :end, or a map."
  [x]
  (and (vector? x)
       (= 2 (count x))
       (let [meta (second x)]
         (or (nil? meta)
             (= :end meta)
             (map? meta)))))

^:rct/test
(comment
  (map zipper? [(-> (zip/vector-zip [1 2]) zip/down) [nil :end] [1 nil] [1 2] [1 2 3] '(1 nil)])
  ;=> [true true true false false false]
  )

(def ^:private ^:dynamic *steps*
  "A volatile of the steps the match may still take, from the :max-steps
   option of compile-pattern, or nil for no limit."
  nil)

(defn- step!
  "Count one step of the match. Throw when it may take no more."
  []
  (when-let [steps *steps*]
    (when (neg? (vswap! steps dec))
      (throw (ex-info "The match takes too many steps" {::steps steps})))))

(defn- index-of
  "The position of zipper `z` in its sequence."
  [z]
  (or (::index (meta z)) (count (zip/lefts z))))

(defn zip-advance
  "Advance zipper to next sibling. Returns end-marker if no more siblings.
   Unlike zip/next, this does NOT descend into nested sequences.
   The end marker preserves the tree root for later reconstruction."
  [z]
  (step!)
  (let [index (inc (index-of z))]
    (if-let [right (zip/right z)]
      (vary-meta right assoc ::index index)
      ;; No more siblings - create end marker that preserves the tree
      ;; Store the root in metadata so zip/root equivalent can be retrieved
      (with-meta [nil :end] {::zip-root (zip/root z) ::index index}))))

^:rct/test
(comment
  ;; the next sibling, or an end marker that keeps the root
  (zip/node (zip-advance (-> (zip/vector-zip [1 2]) zip/down))) ;=> 2
  (let [z (zip-advance (-> (zip/vector-zip [1]) zip/down))]
    [z (::zip-root (meta z))])
  ;=> [[nil :end] [1]]

  ;; each keeps its position
  (map index-of (take 3 (iterate zip-advance (-> (zip/vector-zip [1 2]) zip/down)))) ;=> [0 1 2]
  )

(defn- match-element
  "`zmr` after `child` matched `v`, the element at its zipper, with the zipper
   `next-zip` returns for the value of `child`. A failure and an opaque value
   hold the index of the element."
  [zmr child v next-zip]
  (let [zip (:val zmr)
        result (child (assoc (without-opaque zmr) :val v))
        merged (if (failure? result)
                 result
                 (-> zmr
                     (assoc :val (next-zip (:val result)))
                     (merge-vars (cond-> result (:opaque result) (nest-opaque (index-of zip))))))]
    (cond-> merged (failure? merged) (nest-failure (index-of zip)))))

(defn mzone
  "A sub-matcher means a single value matches by the `child` matcher"
  [child]
  (matcher :subseq
           (fn [zmr]
             (let [zip (:val zmr)]
               (cond
                 (not (zipper? zip))
                 (fail "expected zipper context (use [pattern*] for sequence matching)" :subseq zip)

                 (zip/end? zip)
                 (fail "unexpected end of sequence" :subseq nil)

                 :else
                 (let [node (zip/node zip)]
                   (match-element zmr child node
                                  #(zip-advance (if (= node %) zip (zip/replace zip %))))))))
           ::under [child]))

^:rct/test
(comment
  ;; matches the element and advances, replacing an element child changed
  (let [z (-> (zip/vector-zip [3 4]) zip/down)]
    [((mzone (mvar 'a (mval 3))) (vmr z))
     (zip/root (:val ((mzone (msub inc)) (vmr z))))
     ((mzone (mval 4)) (vmr z))])
  ;=>> [{:vars {'a 3}} [4 4] failure?]

  ;; fails at the end, and on a value that is not a zipper
  [((mzone wildcard) (vmr [nil :end])) ((mzone wildcard) (vmr '(1 2)))]
  ;=>> [{:reason "unexpected end of sequence"} failure?]
  )

(defn- then
  "The step that runs `m` on `mr` and goes on with `f` of its result. When `m`
   may suspend, it does not run yet, so a chain of such matchers nests no
   calls."
  [m mr f]
  (if (::start (meta m)) {::run #(start m mr) ::then f} (f (m mr))))

(defn- remember-failures
  "`nxt`, the matchers after a part of variable length. Where it failed, it
   does not run again for the same values of its variables. Keeps the last
   failure of each position only, which bounds the memory a match takes.
   Always suspends, whatever `nxt` is."
  [nxt]
  (let [syms (::vars (meta nxt))
        run (fn [{:keys [val vars failures] :as zmr}]
              (step!)
              (let [k [nxt (index-of val)]
                    [seen failure] (some-> failures
                                           deref
                                           (get k))
                    same? #(and (= (contains? seen %) (contains? vars %))
                                (identical? (get seen %) (get vars %)))]
                (if (and failure (every? same? syms))
                  failure
                  (then nxt
                        zmr
                        (fn [result]
                          (when (and failures (failure? result))
                            (vswap! failures assoc k [vars result]))
                          result)))))]
    (with-meta (comp finish run) (assoc (meta nxt) ::start run))))

^:rct/test
(comment
  ;; runs again at another position or for another value of its variable
  (let [runs (atom 0)
        nxt  (remember-failures (mzone (mvar 'a (mpred (fn [_] (swap! runs inc) false)))))
        z    (-> (zip/vector-zip [1 2]) zip/down)
        zmr  (assoc (vmr z) :failures (volatile! {}))]
    (run! nxt [zmr zmr (assoc zmr :val (zip-advance z)) (assoc zmr :vars '{b 1})
               (assoc zmr :vars '{a nil}) (assoc zmr :vars '{a 1})])
    [@runs (count @(:failures zmr))])
  ;=> [4 2]
  )

(defn- optional [x] (some-> x meta ::optional))

(defn- expand-optionals
  "Expand optional sub-matchers into proper alternatives.
   Each optional is expanded with its successors as nxt, chaining optionals
   together (required for lazy/greedy semantics)."
  [sub-matchers]
  (reduce (fn [acc head]
            (if-let [opt-fn (optional head)]
              [(opt-fn head acc)]
              (cons head acc)))
          []
          (reverse sub-matchers)))

^:rct/test
(comment
  ;; an optional takes the matchers after it as its continuation
  (map (comp count expand-optionals)
       [[(mzone wildcard) mterm] [(mzoption wildcard) (mzone wildcard) mterm]])
  ;=> [2 1]
  )

(defn mzsubseq
  "a sub-matcher can contains `sub-matchers`, bind the result to `sym` if not nil,
   if a `len` is specified, bind the part of `len`"
  ([sub-matchers sym]
   (mzsubseq sub-matchers sym nil))
  ([sub-matchers sym len]
   (let [children (expand-optionals sub-matchers)]
     (matcher :subseq
              (fn [zmr]
                (let [result (reduce (fn [[zmr' acc] child]
                                       (let [zv (:val zmr')
                                             child-result (child zmr')]
                                         (if (failure? child-result)
                                           (reduced child-result)
                                           [child-result
                                            (cond-> acc (not (zip/end? zv)) (conj (zip/node zv)))])))
                                     [(cond-> zmr sym without-opaque) []]
                                     children)]
                  (if (failure? result)
                    result
                    (let [[rslt vals] result]
                      (if sym
                        (bind-or-unknown rslt (:opaque zmr) sym (cond->> vals (some? len) (take len)))
                        rslt)))))
              ::under children
              ::binds sym))))

^:rct/test
(comment
  ;; binds the elements its matchers consumed
  ((mseq [(mzsubseq (repeat 2 (mzone (mpred even?))) 'a) (mzone (mpred odd?)) mterm])
   (vmr [2 4 7]))
  ;=>> {:vars {'a [2 4]}}

  ;; a failure holds the path into the element that failed
  (:path ((mseq [(mzsubseq [(mzone wildcard) (mzone (mmap {:a (mval 2)}))] nil)]) (vmr [1 {:a 3}])))
  ;=> [1 :a]
  )

(defn- mzmissing
  "A sub-matcher that matches no element, and runs `child` on nil in its place."
  [child]
  (matcher :subseq
           (fn [zmr]
             (match-element zmr child nil (constantly (:val zmr))))
           ::under [child]))

^:rct/test
(comment
  ;; binds what child makes of nil and stays at its element, or fails there
  (let [z (-> (zip/vector-zip [3]) zip/down)
        m (mzmissing (mvar 'a (mchain [(msub (constantly 0)) (mpred even?)])))]
    [(= z (:val (m (vmr z)))) (:vars (m (vmr z)))
     (:path ((mzmissing (mpred some?)) (vmr (zip-advance z))))])
  ;=> '[true {a 0} [1]]
  )

(defn- in-order
  "A sub-matcher that runs `children`, which expand-optionals returned, one
   after the other. The last one, which holds the rest of the sequence after an
   optional, may suspend."
  [children]
  (let [before (butlast children)
        end (last children)]
    (matcher :subseq
               (fn [zmr]
                 (let [zmr' (reduce (fn [acc child]
                                      (let [result (child acc)]
                                        (if (failure? result)
                                          (reduced result)
                                          result)))
                              zmr
                              before)]
                   (if (or (nil? end) (failure? zmr')) zmr' (start end zmr'))))
             ::under children
             ::suspends? true)))

(defn mzoption
  "a sub-matcher matches to `child` optionally, and takes the element when it
   can. With no element, `missing`, when there is one, matches nil."
  ([child] (mzoption child nil))
  ([child missing]
   (matcher :subseq child
            ::under [child]
            ::optional (fn [c nxt]
                         (remember-failures
                           (mor [(in-order (cons (mzone c) nxt))
                                 (in-order (cond->> nxt
                                             missing (cons (mzmissing
                                                             missing))))]))))))

^:rct/test
(comment
  ;; leaves the element to the matchers after it only when they need it
  (map #(:vars ((mseq [(mzoption (mvar 'a wildcard)) % mterm]) (vmr [1])))
       [(mzfilter any? {:sym 'r}) (mzone (mvar 'r wildcard))])
  ;=> '[{a 1 r []} {r 1}]

  ;; with no element, missing matches nil
  (:vars ((mseq [(mzoption (mvar 'a wildcard) (mvar 'a (msub (constantly 0)))) mterm]) (vmr [])))
  ;=> '{a 0}
  )

(defn- zip-root*
  "Get the root of a zipper, handling our custom end-marker.
   For end-markers, retrieves root from metadata."
  [z]
  (if-let [root (::zip-root (meta z))]
    root
    (zip/root z)))

^:rct/test
(comment
  [(zip-root* (with-meta [nil :end] {::zip-root [1]})) (zip-root* (-> (zip/vector-zip [1 2]) zip/down))]
  ;=> [[1] [1 2]]
  )

(defn- like
  "`items` in a collection of the kind of `coll`: a map for a record, a vector
   for a map entry or another collection that has no empty one, and for a map
   when an item is no entry any more."
  [coll items]
  (let [e (if (record? coll) {} (or (empty coll) []))]
    (cond
      ;; into would reverse a list
      (list? e) (apply list items)
      (and (map? e) (not-every? #(and (vector? %) (= 2 (count %))) items)) (vec items)
      :else (into e items))))

^:rct/test
(comment
  (map #(like {:a 1} %) [[[:a 2]] ["b"] [{:k :a} {:k :b}]]) ;=> [{:a 2} ["b"] [{:k :a} {:k :b}]]
  )

(defn mseq
  "a matcher matches a sequence by its `sub-matchers`"
  [sub-matchers]
  (let [children (expand-optionals sub-matchers)]
    (matcher
      :seq (fn [mr]
             (let [original (:val mr)]
               (if-not (seqable? original)
                 (fail (str "expected seqable, got " (pr-str (type original)))
                       :seq
                       original)
                 ;; Use zip/down to enter sequence. For empty seqs, down returns nil,
                 ;; so we use end-marker with original preserved in metadata.
                 (let [items (seq original)
                       z (zip/seq-zip items)
                       initial-z (or (zip/down z)
                                     (with-meta [nil :end] {::zip-root items}))
                       result (reduce (fn [zmr child]
                                        (let [child-result (child zmr)]
                                          (if (failure? child-result)
                                            (reduced child-result)
                                            child-result)))
                                (assoc mr
                                  :val initial-z
                                  :failures (volatile! {}))
                                children)]
                   (if (failure? result)
                     result
                     (vapply (assoc result :failures nil)
                             (fn [z]
                               (let [matched (zip-root* z)]
                                 (cond (or (not (coll? original))
                                           (not (seqable? matched))
                                           (string? matched))
                                         matched
                                       ;; no element replaced: a copy would realize a lazy one
                                       (and (seq? original)
                                            (identical? items matched))
                                         original
                                       :else (like original matched))))))))))
      ::under children)))

^:rct/test
(comment
  ;; a vector stays a vector, a list a list
  (let [m (mseq [(mzone wildcard) mterm])]
    [(vector? (:val (m (vmr [1])))) (list? (:val (m (vmr '(1)))))])
  ;=> [true true]

  ;; a map entry gives a vector, a record a map
  (map #(:val ((mseq [(mzone wildcard)]) (vmr %))) [(first {:a 1}) (vmr 1)])
  ;=> [[:a 1] {:val 1 :vars {} :opaque nil :failures nil}]

  ;; a seqable that is not a collection, such as a string, gives a seq
  (:val ((mseq [(mzone wildcard) mterm]) (vmr "a"))) ;=> [\a]

  ;; an empty seq
  ((mseq [mterm]) (vmr [])) ;=>> {:val []}

  ;; fails on what is not seqable, and when a matcher fails
  [((mseq []) (vmr 3)) ((mseq [(mzone (mval 1))]) (vmr [2]))] ;=>> [failure? failure?]
  )

(def mterm
  "a matcher tests if it is the end of a seq"
  (matcher :subseq
           (fn [zmr]
             (let [zip (:val zmr)]
               (if (zip/end? zip)
                 zmr
                 (fail "expected end of sequence" :subseq (zip/node zip)))))))

^:rct/test
(comment
  (map mterm [(vmr [nil :end]) (vmr (-> (zip/vector-zip [3]) zip/down))])
  ;=>> [{:val [nil :end]} {:reason "expected end of sequence"}]
  )

(defn- stopping-failure
  "The :opaque failure in `result`, what a matcher gave for the element at
   `index`, with that index in its path. Else nil."
  {:examples {[nil 1] nil
              [(vmr 1) 1] nil
              [(fail "r" :val 1) 1] nil
              [(fail "r" :opaque 1) 0] (fail "r" :opaque 1 [0] 1)
              [(fail "r" :opaque 1 [:a] 1) 2] (fail "r" :opaque 1 [2 :a] 2)}}
  [result index]
  (when (= :opaque (:matcher-type result)) (nest-failure result index)))

(defn- try-match-elements
  "Try to match elements from zipper using child matcher.
   Returns [items positions opaques] where items are matched elements,
   positions the zippers at each and after the last, and opaques maps an
   item's index to the opaque values it met, by their path in the sequence.
   Its metadata holds, as ::opaque-failure, the failure of the element that
   ended the items when a test of it met an opaque value."
  [child zmr max-len]
  (loop [items []
         positions [(:val zmr)]
         opaques {}]
    (let [z (peek positions)
          result (when-not (or (and max-len (>= (count items) max-len))
                               (zip/end? z))
                   (child (assoc (without-opaque zmr) :val (zip/node z))))]
      (if (or (nil? result) (failure? result))
        (with-meta [items positions opaques]
          {::opaque-failure (stopping-failure result (index-of z))})
        (recur (conj items (:val result))
               (conj positions (zip-advance z))
               (cond-> opaques
                 (:opaque result) (assoc (count items)
                                    (:opaque (nest-opaque result
                                                          (index-of z))))))))))

^:rct/test
(comment
  ;; stops at max-len, at an element child refuses, or at the end
  (let [zmr (vmr (-> (zip/vector-zip [2 4 5]) zip/down))]
    (map #(let [[items positions] (try-match-elements (mpred even?) zmr %)] [items (map zip/node positions)])
         [1 nil]))
  ;=> [[[2] [2 4]] [[2 4] [2 4 5]]]
  (first (try-match-elements wildcard (vmr (-> (zip/vector-zip [1 2]) zip/down)) nil)) ;=> [1 2]

  ;; with the opaque values of each element, at its position
  (last (try-match-elements (binding [*opaque* #{:e}] (mmap {}))
                            (vmr (-> (zip/vector-zip [0 {} :e]) zip/down zip/right)) nil))
  ;=> {1 {[2] :e}}
  )

(defn- take-length
  "`zmr` with what `attempt`, the match of the rest after the first `len`
   items, bound and met, and with these items bound to `sym` when there is
   one. A failure when `sym` has another value: an :opaque one has the path of
   the first opaque value in the items, or else of their start.
   The vector is what try-match-elements returns."
  {:examples {;; binds the items, or nothing without sym
              [(vmr [nil nil]) [[1 2] [[nil nil]] {}] 1 (vmr [nil :end]) 'a]
                (vmr [nil nil] '{a [1]})
              [(vmr [nil nil]) [[1 2] [[nil nil]] {}] 1 (vmr [nil :end]) nil]
                (vmr [nil nil])
              ;; sym has another value
              [(vmr [nil nil] '{a 1}) [[1] [[nil nil]] {}] 1
               (vmr [nil :end] '{a 1}) 'a]
                (fail "binding conflict for 'a'" :bind [nil nil])
              ;; and an item holds an opaque value
              [(vmr [nil nil] '{a 1}) [[:e] [[nil nil]] {0 {[0 :b] :e}}] 1
               (vmr [nil :end] '{a 1}) 'a]
                (fail "a test met an opaque value" :opaque :e [0 :b] 0)}}
  [zmr [items positions opaques] len attempt sym]
  (let [met (apply merge (keep (fn [[i o]] (when (< i len) o)) opaques))
        result (cond-> (merge-vars zmr
                                   (cond-> attempt
                                     met (update :opaque merge met)))
                 sym (-bind sym (unknown-or met (take len items))))]
    (cond-> result
      (= :opaque (:matcher-type result))
        (assoc :path (or (ffirst met) [(index-of (first positions))])))))

(defn- settles?
  "Whether no other length is tried after one that gave `result`: it matches,
   or the rest matched, as `attempt` tells, but its items do not fit their
   variable. With an `opaque-fail`, the :opaque failure of a length, only a
   match settles."
  {:examples {[(vmr 1) (vmr 1) nil] true
              [(vmr 1) (vmr 1) (fail "r" :opaque 1)] true
              [(vmr 1) (fail "r" :bind 1) nil] true
              [(vmr 1) (fail "r" :bind 1) (fail "r" :opaque 1)] false
              [(fail "r" :val 1) (fail "r" :val 1) nil] false
              [(fail "r" :opaque 1) (fail "r" :opaque 1) (fail "r" :opaque 1)]
                false}}
  [attempt result opaque-fail]
  (or (not (failure? result))
      (and (not (failure? attempt)) (nil? opaque-fail))))

(defn- try-lengths
  "Try matching at different lengths in order, gives first success or failure:
   a step, which suspends when `nxt-matcher` may, as remember-failures does.
   When no length matches, the failure is the first :opaque one, if any: that
   of the element that ended the items, or of a length.
   `lengths` is a seq of lengths to try (e.g., (range min max) or (range max min -1)).
   `found` is what try-match-elements returns. `opaque-fail` is the :opaque
   failure so far."
  ([zmr found lengths nxt-matcher sym]
   (try-lengths zmr
                found
                lengths
                nxt-matcher
                sym
                (::opaque-failure (meta found))))
  ([zmr [items positions :as found] lengths nxt-matcher sym opaque-fail]
   (if-let [[len & more] (seq lengths)]
     (then nxt-matcher
           (assoc zmr :val (nth positions len))
           (fn [attempt]
             (let [result (if (failure? attempt)
                            attempt
                            (take-length zmr found len attempt sym))
                   opaque-fail (or opaque-fail
                                   (when (= :opaque (:matcher-type result))
                                     result))]
               (if (settles? attempt result opaque-fail)
                 result
                 (try-lengths zmr found more nxt-matcher sym opaque-fail)))))
     (or opaque-fail (fail "no length worked" :subseq items)))))

^:rct/test
(comment
  ;; the first length after which the rest matches, its items bound to sym
  (let [zmr (vmr (-> (zip/vector-zip [1 2 3]) zip/down))
        nxt (mzsubseq [(mzone (mval 3)) mterm] nil)
        found (try-match-elements wildcard zmr nil)]
    [(try-lengths zmr found [0 1 2] nxt 'a) (try-lengths zmr found [0 1] nxt 'a)])
  ;=>> [{:vars {'a [1 2]}} failure?]

  ;; binds an Unknown when one of those items holds an opaque value
  (let [zmr (vmr (-> (zip/vector-zip [1 2 3]) zip/down))
        nxt (mzsubseq [(mzone (mval 3)) mterm] nil)
        found (assoc (try-match-elements wildcard zmr nil) 2 {1 {[1] :e}})
        r (try-lengths zmr found [2] nxt 'a)]
    [(unknown? ((:vars r) 'a)) (:opaque r)])
  ;=> [true {[1] :e}]
  )

(defn- rest-of
  "A sub-matcher of whatever is left, with `nxt`, the end, that does not visit
   it: nothing is bound, and a lazy sequence stays as it is."
  [zc nxt]
  (matcher :subseq (fn [zmr]
                     (let [z (:val zmr)]
                       (cond-> zmr
                         (not (zip/end? z)) (assoc :val
                                              (with-meta [nil :end]
                                                {::zip-root (zip/root z)
                                                 ::index (index-of z)})))))
           ::under (cons zc nxt)))

(defn mzrepeat
  "a sub-matcher repeats the `child` matcher with minimum length of `min-len`,
  Options:
   - `max-len` if it's length is flexible (nil means unbounded - uses actual sequence length)
   - `greedy?` if true, match maximum first then backtrack; if false, match minimum first
   - `sym` if we bind the whole sub-seq to a symbol
  With a flexible length, it takes any length that matches. When none does, it
  fails with :opaque, with the path and value of the opaque element, if an
  attempt failed because a test met an opaque value or an Unknown."
  ([child min-len {:keys [max-len greedy? sym] :as opts}]
   (let [zc (mzone child)]
     (if (contains? opts :max-len)
       ;; Dynamic matching - determine length at runtime based on actual sequence
       (vary-meta
         zc
         assoc
         ::optional
         (fn [_c nxt]
           (if (and (= :wildcard (::matcher-type (meta child)))
                    (nil? sym)
                    (nil? max-len)
                    (zero? min-len)
                    (= [mterm] nxt))
             (rest-of zc nxt)
             (let [nxt-matcher (remember-failures (in-order nxt))]
               (matcher
                 :subseq
                   (fn [zmr]
                     ;; Collect all matching elements up to max-len (nil = unbounded)
                     (let [[items :as found]
                             (try-match-elements child zmr max-len)
                           item-count (count items)]
                       (if (< item-count min-len)
                         (or (::opaque-failure (meta found))
                             (fail (str "need at least " min-len
                                        " elements, got " item-count)
                                   :subseq
                                   items))
                         ;; Generate length sequence based on greedy vs lazy
                         (let [lengths (if greedy?
                                         (range item-count (dec min-len) -1)
                                         (range min-len (inc item-count)))]
                           (try-lengths zmr found lengths nxt-matcher sym)))))
                 ::under (cons zc nxt)
                 ::binds sym
                 ::suspends? true)))))
       ;; Fixed length - match exactly min-len elements
       (mzsubseq (repeat min-len zc) sym)))))

^:rct/test
(comment
  ;; without :max-len, exactly min-len elements
  ((mseq [(mzrepeat (mpred even?) 2 {:sym 'a}) mterm]) (vmr [2 4])) ;=>> {:vars {'a [2 4]}}
  ;; with :max-len, fewer than min-len elements fail
  ((mseq [(mzrepeat (mpred even?) 2 {:max-len nil}) mterm]) (vmr [2 3])) ;=>> failure?
  ;; ?_* at the end does not visit what is left, so a lazy sequence stays lazy
  (let [made (atom 0)
        lazy (fn from [n]
               (lazy-seq (swap! made inc)
                         (when (< n 100) (cons n (from (inc n))))))
        r ((core->matcher '(?
                            :seq
                            (? :repeat (? :any) :min 0 :max 3 :as x :greedy)
                            (? :repeat (? :any) :min 0 :max nil)
                            (? :term)))
            (vmr (lazy 0)))]
    [(:vars r) (< @made 10)])
  ;=> '[{x [0 1 2]} true]
  ;; nor meets an opaque value there
  (:opaque
    ((binding [*opaque* #{:e}]
       (core->matcher
         '(? :seq (? :any) (? :repeat (? :any) :min 0 :max nil) (? :term))))
      (vmr [1 :e])))
  ;=> nil
  ;; lazy takes as few elements as it can, greedy as many
  (map #(:vars ((mseq [(mzrepeat wildcard 0 {:max-len nil :sym 'a :greedy? %})
                       (mzfilter any? {:sym 'r})])
                 (vmr [1 2])))
    [false true])
  ;=> '[{a () r [1 2]} {a (1 2) r []}]
)

^:rct/test
(comment
  (= (select-keys ((compile-pattern '[(?_ :skip 1) :x] {:opaque :error})
                    (vmr [:a {:error 1}]))
                  [:matcher-type :path :value])
     {:matcher-type :opaque :path [1] :value {:error 1}})
  ;=> true
  (= (select-keys ((compile-pattern '[?b ?b*! :x ?_*] {:opaque :error})
                    (vmr [:k :m :x {:error 1}]))
                  [:matcher-type :path :value])
     {:matcher-type :opaque :path [3] :value {:error 1}})
  ;=> true
  (= (select-keys ((compile-pattern '[?_* (?a+ :when keyword?)]
                                    {:opaque :error})
                    (vmr [1 {:error 1}]))
                  [:matcher-type :path :value])
     {:matcher-type :opaque :path [1] :value {:error 1}})
  ;=> true
)

(defn mzfilter
  "A sub-matcher that filters remaining elements by `pred`, collecting matches.
   Consumes all remaining elements but only keeps those matching pred.
   Options:
   - `sym` if we bind the filtered elements to a symbol, or an Unknown when
     an element is an opaque value"
  [pred {:keys [sym]}]
  (let [opaque *opaque*]
    (matcher :subseq
             (fn [zmr]
               (loop [z (:val zmr)
                      filtered []
                      met nil]
                 (if (zip/end? z)
                   (cond-> (assoc zmr :val z)
                     met (update :opaque merge met)
                     sym (-bind sym (unknown-or met filtered)))
                   (let [node (zip/node z)]
                     (if (and opaque (opaque node))
                       (recur (zip-advance z) filtered (assoc met [(index-of z)] node))
                       (recur (zip-advance z) (cond-> filtered (pred node) (conj node)) met))))))
             ::binds sym)))

^:rct/test
(comment
  ((mseq [(mzfilter even? {:sym 'evens})]) (vmr [1 2 3 4])) ;=>> {:vars '{evens [2 4]}}

  ;; binds an Unknown when an element is an opaque value
  (let [r ((binding [*opaque* #{:e}] (mseq [(mzfilter even? {:sym 'evens})])) (vmr [2 :e]))]
    [(unknown? ((:vars r) 'evens)) (:opaque r)])
  ;=> [true {[1] :e}]
  )

(defn mzfirst
  "A sub-matcher that finds the first element matching `pred`.
   Consumes all remaining elements but returns only the first match as :val.
   Fails if no element matches.
   Options:
   - `sym` if we bind the found element to a symbol"
  [pred {:keys [sym]}]
  (let [opaque *opaque*]
    (matcher :subseq
             (fn [zmr]
               (loop [z (:val zmr)]
                 (if (zip/end? z)
                   (fail "no element matches predicate" :first nil)
                   (let [node (zip/node z)]
                     (cond
                       (and opaque (opaque node))
                       (assoc (opaque-failure node) :path [(index-of z)])

                       (pred node)
                       ;; Found it - create a fake end-zipper where zip/root returns the found value
                       ;; [value :end] is a zipper at end position, zip/root returns (node loc) = value
                       (cond-> (assoc zmr :val [node :end])
                         sym (-bind sym node))

                       :else
                       (recur (zip-advance z)))))))
             ::tests? true
             ::binds sym)))

^:rct/test
(comment
  ;; the first element pred accepts, or a failure when none does
  [((mseq [(mzfirst even? {:sym 'e})]) (vmr [1 4 6])) ((mseq [(mzfirst neg? {})]) (vmr [1]))]
  ;=>> [{:val 4 :vars '{e 4}} failure?]

  ;; fails with :opaque at an opaque value before that element
  ((binding [*opaque* #{:e}] (mseq [(mzfirst even? {})])) (vmr [1 :e 2]))
  ;=>> {:matcher-type :opaque :path [1]}
  )

(defn mzcollect
  "A sub-matcher that collects all remaining elements matching pred into sym.
   Requires at least min-len elements (default 1)."
  ([pred sym] (mzcollect pred sym 1))
  ([pred sym min-len]
   (matcher :collect
            (fn [zmr]
              (loop [z (:val zmr)
                     items []]
                (if (zip/end? z)
                  (if (>= (count items) min-len)
                    (-bind (assoc zmr :val z) sym items)
                    (fail (str "need at least " min-len " elements, got " (count items)) :collect items))
                  (let [node (zip/node z)]
                    (if (pred node)
                      (recur (zip-advance z) (conj items node))
                      (if (>= (count items) min-len)
                        (-bind (assoc zmr :val z) sym items)
                        (fail "element doesn't match" :collect node))))))))))

^:rct/test
(comment
  ;; collects the elements pred accepts up to the first it refuses, at least min-len
  (map #((mzcollect even? 'a 1) (vmr %))
       [(-> (zip/vector-zip [2 4]) zip/down) (-> (zip/vector-zip [2 3]) zip/down)
        (-> (zip/vector-zip [3]) zip/down) [nil :end]])
  ;=>> [{:vars {'a [2 4]}} {:vars {'a [2]}} {:reason "element doesn't match"} failure?]
  )

(defn mchain
  "Chain multiple matchers sequentially - output of one feeds into next"
  [children]
  (matcher :chain
           (fn [mr]
             (reduce (fn [mr' child]
                       (let [result (child mr')]
                         (if (failure? result)
                           (reduced result)
                           result)))
                     mr children))
           ::under children))

^:rct/test
(comment
  ;; feeds each matcher's result to the next, stops at a failure
  (map (mchain [(msub inc) (mpred even?)]) [(vmr 1) (vmr 2)]) ;=>> [{:val 2} failure?]
  )

;;=============================================================================
;; SECTION 3: Pattern DSL and Compilation
;;=============================================================================

;;-----------------------------------------------------------------------------
;; Customizable Symbol/Form Resolution
;;-----------------------------------------------------------------------------
;; Supports automatic SCI detection for sandboxed evaluation.
;; When SCI (org.babashka/sci) is on the classpath, it's used by default.
;; Otherwise falls back to clojure.core/resolve and eval (CLJ/CLJR only).
;;
;; Users can override via :resolve and :eval-fn options in compile-pattern,
;; or by binding *resolve-sym* and *eval-form* directly.

;; Check at load time if SCI is available (no runtime penalty)
;; CLJ/CLJR: try to require sci.core
;; CLJS: SCI must be configured explicitly via :resolve/:eval-fn options
#?(:cljs
   (def ^:private sci-available? false)
   :default
   (def ^:private sci-available?
     (try
       (require 'sci.core)
       true
       (catch Exception _ false))))

;; Cached SCI context (created once at load time if SCI available)
#?(:cljs
   (def ^:private sci-ctx nil)
   :default
   (def ^:private sci-ctx
     (when sci-available?
       ((requiring-resolve 'sci.core/init) {}))))

#?(:cljs nil
   :default
   (defn- sci-eval
     "Evaluate form using SCI. Only called when sci-available? is true."
     [form]
     ((requiring-resolve 'sci.core/eval-form) sci-ctx form)))

(def ^:dynamic *resolve-sym*
  "Custom symbol resolver: (fn [sym] -> var-or-value).
   When nil, uses SCI if available, else clojure.core/resolve (CLJ only).
   Bind via :resolve option in compile-pattern."
  nil)

(def ^:dynamic *eval-form*
  "Custom form evaluator: (fn [form] -> value).
   When nil, uses SCI if available, else clojure.core/eval (CLJ only).
   Bind via :eval-fn option in compile-pattern."
  nil)

(defn- fn-form?
  "Check if x is a (fn ...) or (fn* ...) form."
  [x]
  (and (seq? x) (contains? #{'fn 'fn*} (first x))))

(defn- default-resolve
  "Default symbol resolver. Uses SCI if available, else clojure.core/resolve."
  [sym]
  #?(:cljs (throw (ex-info "No symbol resolver. Add SCI to dependencies or provide :resolve option."
                           {:symbol sym}))
     :default (if sci-available?
                (sci-eval sym)
                (resolve sym))))

(defn- default-eval
  "Default form evaluator. Uses SCI if available, else clojure.core/eval."
  [form]
  #?(:cljs (throw (ex-info "No form evaluator. Add SCI to dependencies or provide :eval-fn option."
                           {:form form}))
     :default (if sci-available?
                (sci-eval form)
                (eval form))))

(defn resolve-fn
  "Resolve a value to a function. Handles:
   - Functions: returned as-is
   - Symbols: resolved via *resolve-sym*, SCI (if available), or clojure.core/resolve
   - (fn ...) or (fn* ...) forms: evaluated via *eval-form*, SCI, or clojure.core/eval

   SCI is auto-detected: add org.babashka/sci to your deps for sandboxed eval.
   Override via :resolve and :eval-fn options in compile-pattern."
  [x]
  (cond
    (fn? x) x

    (symbol? x)
    (let [resolve-f (or *resolve-sym* default-resolve)
          v (resolve-f x)]
      (if v
        (let [f (if (var? v) @v v)]
          (if (fn? f)
            f
            (throw (ex-info "Symbol does not resolve to a function"
                            {:symbol x :resolved f}))))
        (throw (ex-info "Cannot resolve symbol" {:symbol x}))))

    (fn-form? x)
    (let [eval-f (or *eval-form* default-eval)
          f (eval-f x)]
      (if (fn? f)
        f
        (throw (ex-info "Form did not evaluate to a function"
                        {:form x :result f}))))

    :else (throw (ex-info "Expected function, symbol, or fn form" {:value x :type (type x)}))))

^:rct/test
(comment
  ;; a function as is
  (resolve-fn odd?) ;=> odd?

  ;; a symbol, through the resolver, which may return a var or a value
  ((resolve-fn 'odd?) 3) ;=> true
  (binding [*resolve-sym* (constantly #'odd?)] ((resolve-fn 'x) 3)) ;=> true

  ;; a symbol that does not resolve, or not to a function
  (binding [*resolve-sym* (constantly nil)] (resolve-fn 'x))
  ;throws=>> {:error/message "Cannot resolve symbol"}
  (binding [*resolve-sym* (constantly 42)] (resolve-fn 'x))
  ;throws=>> {:error/message "Symbol does not resolve to a function"}

  ;; a fn form, through the evaluator
  ((resolve-fn '(fn [x] (odd? x))) 3) ;=> true
  (binding [*eval-form* (constantly 42)] (resolve-fn '(fn [] 42)))
  ;throws=>> {:error/message "Form did not evaluate to a function"}

  ;; anything else
  (resolve-fn 42) ;throws=>> {:error/message "Expected function, symbol, or fn form"}
  )

(def ^:private matcher-specs* (atom {}))

(defn defmatcher
  "Define a matcher type specification.
   type - keyword like :pred, :val, etc.
   args - human-readable argument format string
   parse - matcher that validates and extracts arguments
   make - a (fn [vars] ...) that creates the matcher from parsed vars
   opts - optional map:
     :subseq?      - true for subsequence matchers
     :pattern-arg? - (fn [args i]), whether argument i is a pattern, and not
                     data to keep as written; by default each one is"
  ([type args parse make]
   (swap! matcher-specs* assoc type
          {:args args
           :parse parse
           :make make}))
  ([type args parse make opts]
   (swap! matcher-specs* assoc type
          (merge {:args args
                  :parse parse
                  :make make}
                 opts))))

(defmatcher :pred "(? :pred <fn>)"
  (mzone (mvar 'f wildcard))
  (vars-> [f] (mpred (resolve-fn f)))
  {:pattern-arg? (constantly false)})

(defmatcher :val "(? :val <value>)"
  (mzone (mvar 'val wildcard))
  (vars-> [val] (mval val))
  {:pattern-arg? (constantly false)})

(defmatcher :any "(? :any)"
  mterm  ;; no args expected
  (vars-> [] (matcher :wildcard identity)))

^:rct/test
(comment
  ;; made while *opaque* is bound, it records an opaque value
  ((binding [*opaque* #{1}] (core->matcher '(? :any))) (vmr 1))
  ;=>> {:opaque {[] 1}}
  )

(defn- check-data
  "Throws when `x`, the data `what` names, holds a variable: it would not bind."
  [what x]
  (when (contains-variables? x)
    (throw (ex-info (str what " holds a variable") {:value x}))))

(defmatcher :map "(? :map <key> <pattern>...)"
  ;; Collect key-pattern pairs as flat variadic args
  ;; Keys can be keywords (record access) or any value (indexed lookup)
  (mzcollect (constantly true) 'pairs 0)
  (vars-> [pairs]
          (when-not (and (even? (count pairs))
                         (every? matcher-type (take-nth 2 (rest pairs))))
            (throw (ex-info "Invalid :map args: expected alternating keys and matchers"
                            {:pairs pairs})))
          (doseq [[k v] (partition 2 pairs)]
            (check-data "Key" k)
            (when-not (value-matcher? v)
              (throw (ex-info (str (schema/with-key "Key" k) " has a part of a sequence, such as ?x*. Put it in a sequence, as in [?x*]")
                              {:key k}))))
          (when-not (or (empty? pairs) (apply distinct? (take-nth 2 pairs)))
            (throw (ex-info "A key of (? :map ...) is there twice" {:pairs pairs})))
          (mmap (apply hash-map pairs)))
  {:pattern-arg? (fn [_ i] (odd? i))})

^:rct/test
(comment
  ;; keys and patterns must alternate
  (core->matcher '(? :map :a)) ;throws=>> {:error/data {:pairs [:a]}}

  ;; a key must not hold a variable
  (core->matcher '(? :map [nil {:name ?n}] (? :any)))
  ;throws=>> {:error/message "Key holds a variable"}

  ;; a key is there once, and its pattern matches a value
  (core->matcher '(? :map :a (? :val 1) :a (? :val 2)))
  ;throws=>> {:error/message "A key of (? :map ...) is there twice"}
  (core->matcher '(? :map :a (? :repeat (? :any))))
  ;throws=>> {:error/data {:key :a}}
  )

(defmatcher :one "(? :one <matcher>)"
  (mzone (mvar 'child (mpred value-matcher?)))
  (vars-> [child] (mzone child))
  {:subseq? true})

(defmatcher :optional "(? :optional <matcher> [<matcher with no element>])"
  (mzsubseq [(mzone (mvar 'child (mpred value-matcher?)))
             (mzoption (mvar 'missing (mpred value-matcher?)))]
            nil)
  (vars-> [child missing] (mzoption child missing))
  {:subseq? true})

(defn- repeat-options
  "The options of :repeat in `args`, as a map. Throws on one it does not know,
   one there twice, or a wrong value."
  [args]
  (let [{:keys [min max as] :as opts}
        (loop [[k & more :as args] args
               opts {}]
          (cond
            (empty? args) (merge {:min 0} opts)
            (contains? opts k) (throw (ex-info (str ":repeat option " k " is there twice") {:option k}))
            (= :greedy k) (recur more (assoc opts :greedy true))
            (and (#{:min :max :as} k) (seq more)) (recur (rest more) (assoc opts k (first more)))
            :else (throw (ex-info (str "Unknown :repeat option " (pr-str k) ", or one with no value") {:option k}))))]
    (when-not (and (nat-int? min) (or (nil? max) (and (nat-int? max) (<= min max))))
      (throw (ex-info (str ":repeat needs counts with :min <= :max, got " (pr-str min) " and " (pr-str max)) opts)))
    (when-not (or (nil? as) (symbol? as))
      (throw (ex-info (str ":as takes a symbol, got " (pr-str as)) opts)))
    opts))

^:rct/test
(comment
  ;; in any order
  (repeat-options '[:greedy :as x :min 1 :max 2]) ;=> '{:min 1 :max 2 :as x :greedy true}

  ;; an unknown option, one with no value, one there twice, and wrong values
  (repeat-options [:mx 3]) ;throws=>> {:error/data {:option :mx}}
  (repeat-options [:min]) ;throws=>> {:error/data {:option :min}}
  (repeat-options [:min 1 :min 2]) ;throws=>> {:error/message ":repeat option :min is there twice"}
  (repeat-options [:min "a"]) ;throws=>> {:error/data {:min "a"}}
  (repeat-options [:min 3 :max 1]) ;throws=>> {:error/data {:min 3 :max 1}}
  (repeat-options [:as "x"]) ;throws=>> {:error/data {:as "x"}}
  )

(defmatcher :repeat "(? :repeat <matcher> [:min <n>] [:max <n>] [:as <sym>] [:greedy])"
  ;; Collect matcher and all remaining args
  (mzsubseq [(mzone (mvar 'child (mpred value-matcher?)))
             (mzcollect (constantly true) 'rest 0)]
            nil)
  (vars-> [child rest]
          (when-let [syms (seq (::vars (meta child)))]
            (throw (ex-info (str "A variable under :repeat binds nothing: " (pr-str syms) ". Bind the elements with :as")
                            {:vars syms})))
          (let [{:keys [min max as greedy]} (repeat-options rest)]
            (check-data ":as" as)
            (mzrepeat child min {:max-len max :greedy? greedy :sym as})))
  {:subseq? true :pattern-arg? (fn [_ i] (zero? i))})

^:rct/test
(comment
  (core->matcher '(? :repeat (? :var x (? :any)))) ;throws=>> {:error/data {:vars '[x]}}
  )

(defmatcher :seq "(? :seq <matcher>...)"
  ;; Collect matchers as variadic args
  (mzcollect matcher-type 'children 0)
  (vars-> [children] (mseq children)))

(defmatcher :term "(? :term)"
  mterm
  (vars-> [] mterm)
  {:subseq? true})

(defmatcher :var "(? :var <sym> <matcher>)"
  (mzsubseq [(mzone (mvar 'sym (mpred symbol?)))
             (mzone (mvar 'child (mpred value-matcher?)))]
            nil)
  (vars-> [sym child] (mvar sym child)))

(defmatcher :or "(? :or <matcher>...)"
  (mzcollect value-matcher? 'alternatives)
  (vars-> [alternatives] (mor alternatives)))

(defmatcher :not "(? :not <matcher>)"
  (mzone (mvar 'child (mpred value-matcher?)))
  (vars-> [child] (mnot child)))

(defmatcher :-> "(? :-> <matcher>...)"
  (mzcollect value-matcher? 'steps)
  (vars-> [steps] (mchain steps)))

(defmatcher :case "(? :case [<sym>] <key> <matcher>...)"
  ;; First optional sym, then collect key-matcher pairs
  (mzsubseq [(mzoption (mvar 'sym (mpred symbol?)))
             (mzcollect (constantly true) 'items 2)]
            nil)
  (vars-> [sym items]
          ;; Validate structure: even count, matchers at odd indices
          (when-not (and (even? (count items))
                         (every? value-matcher? (take-nth 2 (rest items))))
            (throw (ex-info (str "Invalid :case arguments. Expected: "
                                 "(? :case [<sym>] <key> <matcher>...)")
                            {:items items})))
          (run! #(check-data "Key" %) (take-nth 2 items))
          (mcase (vec items) sym))
  {:pattern-arg? (fn [args i] (= (symbol? (first args)) (even? i)))})

^:rct/test
(comment
  ;; keys and patterns must alternate
  (core->matcher '(? :case :a (? :any) :b))
  ;throws=>> {:error/message "Invalid :case arguments. Expected: (? :case [<sym>] <key> <matcher>...)"}

  ;; a key must not hold a variable
  (core->matcher '(? :case [?k] (? :any)))
  ;throws=>> {:error/message "Key holds a variable"}
  )

(defmatcher :filter "(? :filter <pred> [<sym>])"
  (mzsubseq [(mzone (mvar 'pred (mpred value-fn?)))
             (mzoption (mvar 'sym (mpred symbol?)))]
            nil)
  (vars-> [pred sym] (mzfilter pred {:sym sym}))
  {:subseq? true :pattern-arg? (fn [_ i] (pos? i))})

(defmatcher :first "(? :first <pred> [<sym>])"
  (mzsubseq [(mzone (mvar 'pred (mpred value-fn?)))
             (mzoption (mvar 'sym (mpred symbol?)))]
            nil)
  (vars-> [pred sym] (mzfirst pred {:sym sym}))
  {:subseq? true :pattern-arg? (fn [_ i] (pos? i))})

(defmatcher :sub "(? :sub [<matcher>] <fn>)"
  (mzsubseq [(mzoption (mvar 'child (mpred value-matcher?)))
             (mzone (mvar 'f (mpred value-fn?)))]
            nil)
  (vars-> [child f]
          (mchain [(or child wildcard) (msub f)]))
  {:pattern-arg? (fn [args i] (< i (dec (count args))))})

^:rct/test
(comment
  ;; applies f to the value, after the matcher when there is one
  (map #((core->matcher %) (vmr 1)) [(list '? :sub inc) (list '? :sub '(? :val 2) inc)])
  ;=>> [{:val 2} failure?]
  )

(defmatcher :update "(? :update <fn>)"
  (mzone (mvar 'f (mpred value-fn?)))
  (vars-> [f]
          (matcher :update
                   (fn [mr]
                     (let [v (f (:val mr))]
                       (if (reduced? v)
                         (fail @v :update nil)
                         (assoc mr :val v))))))
  {:pattern-arg? (constantly false)})

^:rct/test
(comment
  ;; the result of f, or a failure when f gives a reduced reason
  (map (core->matcher (list '? :update #(if (neg? %) (reduced "negative") (inc %)))) [(vmr 1) (vmr -1)])
  ;=>> [{:val 2} {:reason "negative"}]
  )

(defmatcher :regex "(? :regex <pattern>)"
  (mzone (mvar 'pattern (mpred regex?)))
  (vars-> [pattern]
          (matcher :regex
                   (fn [mr]
                     (let [v (:val mr)]
                       (if-not (string? v)
                         (fail (str "expected string for regex match, got " (pr-str (type v))) :regex v)
                         (if-let [result (re-matches pattern v)]
                           ;; re-matches returns: string (no groups), or vector [full-match & groups]
                           (assoc mr :val (if (string? result) [result] result))
                           (fail (str "regex " pattern " did not match") :regex v)))))
                   ::tests? true))
  {:pattern-arg? (constantly false)})

^:rct/test
(comment
  ;; the match and its groups, in a vector
  (map #(:val ((core->matcher (list '? :regex %)) (vmr "ab"))) [#"a(b)" #"ab"])
  ;=> [["ab" "b"] ["ab"]]

  ;; fails on a string it does not match, and on a value that is not a string
  (map (core->matcher (list '? :regex #"a")) [(vmr "b") (vmr nil)])
  ;=>> [{:reason "regex a did not match"} {:reason "expected string for regex match, got nil"}]
  )

(defn- get-spec
  "Get spec for matcher type, throws if unknown"
  [t]
  (or (get @matcher-specs* t)
      (let [valid-types (keys @matcher-specs*)]
        (throw (ex-info (str "Unknown matcher type: " t "\nValid types: " (sort valid-types))
                        {:type t :valid-types valid-types})))))

^:rct/test
(comment
  (get-spec :nope) ;throws=>> {:error/data {:type :nope}}
  )

(defn make-matcher
  "Construct a matcher from parsed vars using the spec's :make function"
  [{:keys [vars]}]
  ((:make (get-spec (get vars 'type))) vars))

(defn- check-matcher-args
  "Check matcher args and throw descriptive error on failure"
  [zmr]
  (let [t (get-in zmr [:vars 'type])
        spec (get-spec t)
        result ((mzsubseq [(:parse spec) mterm] nil) zmr)]
    (if (failure? result)
      (throw (ex-info (str "Invalid arguments for (? " t " ...)\n"
                           "  Expected: " (:args spec) "\n"
                           "  Error: " (:reason result))
                      {:matcher-type t
                       :expected (:args spec)
                       :failure result}))
      result)))

^:rct/test
(comment
  ;; arguments the spec does not parse
  (core->matcher '(? :val)) ;throws=>> {:error/data {:matcher-type :val :expected "(? :val <value>)"}}

  ;; an argument the spec leaves
  (core->matcher '(? :val 1 2)) ;throws=>> {:error/data {:matcher-type :val}}
  )

(def core-rule
  "Rule for processing (? :type args...) forms"
  (mchain [(mseq [(mzone (mval '?))
                  (mzone (mvar 'type (mpred keyword?)))
                  check-matcher-args])
           (mf make-matcher)]))

(defn rule-of
  "Apply a rule to a pattern, returning the transformed value or nil"
  [rule ptn]
  (some-> ptn vmr rule :val))

^:rct/test
(comment
  ;; the rule's value, or nil when it does not match
  [(fn? (rule-of core-rule '(? :val 1))) (rule-of core-rule '(1 2))] ;=> [true nil]
  )

(defn- core-pattern?
  "Check if x is a core (? :type ...) pattern"
  [x]
  (and (seq? x) (= '? (first x)) (keyword? (second x))))

(defn- mark-extended-var
  "`x`, a list, marked in its metadata as written with a variable first, which
   its first element no longer shows once it is rewritten."
  {:examples {['(?x :when odd?)] '(?x :when odd?)
              [(list '(? :any) :skip 1)] '((? :any) :skip 1)}}
  [x]
  (vary-meta x assoc ::extended-var true))

(defn- extended-var?
  "Whether `x` is a list whose first element is written as a variable symbol,
   also after that element was rewritten, see `mark-extended-var`."
  {:examples {['(?x :when odd?)] true
              ['(?x)] true
              ;; its first element was a variable before it was rewritten
              [(mark-extended-var '((? :var x (? :any)) :when odd?))] true
              ;; its first element is another pattern
              ['((? :var y (? :any)) :when odd?)] false
              ['((?x :when odd?) ?y)] false
              ['(? :any)] false
              ['()] false
              ;; no list
              ['[?y :when odd?]] false
              ['?x] false}}
  [x]
  (and (seq? x)
       (boolean (or (::extended-var (meta x))
                    (and (not= '? (first x)) (variable? (first x)))))))

;;-----------------------------------------------------------------------------
;; Pattern Rewriting (Phase 1)
;;
;; Rewrite rules transform syntax sugar into core (? :type ...) patterns.
;; A rewrite rule is a function: pattern -> core-pattern | nil
;;-----------------------------------------------------------------------------
(defn- walk-patterns
  "`x` with `f` applied to each pattern it holds. Data stays as written: a map
   key, an argument that is no :pattern-arg? of its form, the value of a
   variable's option, and an fn form, which resolve-fn evaluates. A list
   written with a variable first stays an `extended-var?`."
  [f x]
  (cond (fn-form? x) x
        ;; not update-vals: MAGIC runs Clojure 1.10
        (and (map? x) (not (record? x)))
          (reduce-kv (fn [m k v] (assoc m k (f v))) (empty x) x)
        (and (seq? x) (= '? (first x)))
          (let [args (drop 2 x)
                pattern? (:pattern-arg? (get @matcher-specs* (second x))
                                        (constantly true))]
            (apply list
              (concat (take 2 x)
                      (map-indexed (fn [i arg]
                                     (if (pattern? args i) (f arg) arg))
                                   args))))
        (and (seq? x) (variable? (first x))) (mark-extended-var
                                               (cons (f (first x)) (rest x)))
        ;; its first element was rewritten in an earlier pass
        (extended-var? x) (mark-extended-var (walk/walk f identity x))
        :else (walk/walk f identity x)))

^:rct/test
(comment
  ;; f gets the patterns, and not the data beside them
  (map #(walk-patterns (constantly 'p) %)
       '[{:a 1} [1 2] (? :or 1 2) (?x :default 1) (fn [x] x) (?)])
  ;=> '[{:a p} [p p] (? :or p p) (p :default 1) (fn [x] x) (?)]

  ;; each form says which of its arguments are patterns
  (map #(walk-patterns (constantly 'p) %)
       '[(? :val 1) (? :pred f) (? :regex r) (? :update f) (? :map :a 1 :b 2) (? :repeat 1 :min 2) (? :filter f x)
         (? :first f x) (? :sub f) (? :sub 1 f) (? :case :a 1 :b 2) (? :case t :a 1 :b 2)])
  ;=>
  '[(? :val 1) (? :pred f) (? :regex r) (? :update f) (? :map :a p :b p) (? :repeat p :min 2) (? :filter f p)
    (? :first f p) (? :sub f) (? :sub p f) (? :case :a p :b p) (? :case p :a p :b p)]
  )

(defn- rewrite-node
  "What the first of `rules` that matches `x` returns, false included, or `x`
   when none does. A rule matches when it returns anything other than nil."
  [rules x]
  ;; in a vector, so that some does not pass over false
  (if-let [[y] (some #(let [y (% x)] (when (some? y) [y])) rules)]
    y
    x))

(defn rewrite-pattern
  "Rewrite syntax sugar to core patterns, inner patterns first, see
   `walk-patterns`.
   Each rule is a fn: pattern -> core-pattern or nil. The first rule that
   returns anything other than nil, false included, replaces the pattern; only
   nil means no match."
  [ptn rules]
  ((fn rewrite [x] (rewrite-node rules (walk-patterns rewrite x))) ptn))

^:rct/test
(comment
  ;; rewrites bottom-up, keeps map keys and fn forms as they are
  (rewrite-pattern '{?k [?v (fn [?x] ?x)]} [matching-var-rewrite])
  ;=> '{?k [(? :var v (? :any)) (fn [?x] ?x)]}
  )

(defn- wrap-map-value
  "Wrap a pattern value for use in (? :map ...).
   - Core patterns pass through
   - Other values get wrapped in (? :val ...)"
  [v]
  (if (core-pattern? v)
    v
    (list '? :val v)))

^:rct/test
(comment
  (map wrap-map-value ['(? :any) 5]) ;=> '[(? :any) (? :val 5)]
  )

(defn map-rewrite
  "Rewrite map literal {} to (? :map ...) core pattern.
   Wraps non-pattern values in (? :val ...).
   Returns nil if not applicable."
  [x]
  (when (and (map? x) (not (record? x)))
    (apply list '? :map (mapcat (fn [[k v]] [k (wrap-map-value v)]) x))))

^:rct/test
(comment
  (map-rewrite {:a '(? :any)}) ;=> '(? :map :a (? :any))

  ;; nil for anything else, a record included
  [(map-rewrite [1]) (map-rewrite (vmr 1))] ;=> [nil nil]
  )

(defn- subseq-type?
  "Check if a matcher type keyword has :subseq? true in its spec"
  [t]
  (some-> @matcher-specs* (get t) :subseq?))

(defn- subseq-pattern?
  "Check if x is a subseq core pattern like (? :one ...), (? :repeat ...), etc."
  [x]
  (and (seq? x)
       (= '? (first x))
       (subseq-type? (second x))))

^:rct/test
(comment
  (map (comp boolean subseq-pattern?)
       '[(? :one (? :any)) (? :any) 1])
  ;=> [true false false]
  )

(defn- wrap-seq-element
  "Wrap a pattern element for use in (? :seq ...).
   - Subseq patterns (? :one ...), (? :repeat ...) etc. pass through
   - Other patterns get wrapped in (? :one ...)
   - Literal values get wrapped in (? :one (? :val ...))"
  [elem]
  (cond
    ;; Already a subseq pattern - pass through
    (subseq-pattern? elem)
    elem
    ;; Core pattern but not subseq - wrap in :one
    (core-pattern? elem)
    (list '? :one elem)
    ;; Literal value - wrap in :one :val
    :else
    (list '? :one (list '? :val elem))))

^:rct/test
(comment
  (map wrap-seq-element '[(? :one (? :any)) (? :any) 3])
  ;=> '[(? :one (? :any)) (? :one (? :any)) (? :one (? :val 3))]
  )

(defn vector-rewrite
  "Rewrite vector [] to (? :seq ...) core pattern.
   Automatically wraps non-subseq elements in (? :one ...).
   Appends (? :term) to ensure entire sequence is consumed.
   Returns nil if not applicable."
  [x]
  (when (and (vector? x) (not (map-entry? x)))
    (apply list '? :seq (concat (map wrap-seq-element x) ['(? :term)]))))

^:rct/test
(comment
  (vector-rewrite [3]) ;=> '(? :seq (? :one (? :val 3)) (? :term))

  ;; nil for a map entry
  (vector-rewrite (first {:a 1})) ;=> nil
  )

(defn list-rewrite
  "Rewrite list () to (? :seq ...) core pattern.
   Same as vector-rewrite but for lists.
   Returns nil if not applicable or if it's a core pattern. Throws on a list
   that starts with ? and is no core pattern, such as (? or 1 2).
   Note: fn forms are already skipped by rewrite-pattern, so no check needed here."
  [x]
  (when (and (seq? x) (not (core-pattern? x)))
    (when (= '? (first x))
      (throw (ex-info "A core form starts with ? and a keyword, as in (? :or 1 2)" {:form x})))
    (apply list '? :seq (concat (map wrap-seq-element x) ['(? :term)]))))

^:rct/test
(comment
  (list-rewrite '(1 2)) ;=> '(? :seq (? :one (? :val 1)) (? :one (? :val 2)) (? :term))

  (list-rewrite '(? :any)) ;=> nil
  (list-rewrite '(? or 1 2)) ;throws=>> {:error/data {:form '(? or 1 2)}}
  )

(defn- bound-symbol
  "The symbol x of `?x`, rewritten to a core pattern, or `form` as it is."
  [form]
  (let [sym (when (core-pattern? form) (nth form 2 nil))]
    (if (= form (list '? :var sym '(? :any))) sym form)))

(defn- wrap-literal
  "`(? :val x)` for a plain value `x`. Keeps a pattern, a matcher, and a
   symbol, which is more likely a predicate's name than a value."
  [x]
  (if (or (seq? x) (symbol? x) (fn? x)) x (list '? :val x)))

(defn core-form-rewrite
  "Rewrite the arguments of :or, :not, :case and :var: a plain value where
   they take a pattern, and ?x where they take a symbol. Wraps those of :seq
   as a vector does. Throws on ?_ or a quantified variable where they take a
   symbol.
   Returns nil if not applicable."
  [x]
  (when (core-pattern? x)
    (let [[_ t & args] x
          [a & more]   args
          named?       (symbol? (bound-symbol a))
          new-args     (case t
                         :seq       (map wrap-seq-element args)
                         (:or :not) (map wrap-literal args)
                         :var       (cons (bound-symbol a) (map wrap-literal more))
                         :case      (concat (when named? [(bound-symbol a)])
                                            (mapcat (fn [[k & m]] (cons k (map wrap-literal m)))
                                                    (partition-all 2 (if named? more args))))
                         args)]
      (when (and (#{:var :case} t) (core-pattern? a) (not named?))
        (throw (ex-info (str t " needs a name, such as ?x") {:form x})))
      (when (not= args new-args)
        (list* '? t new-args)))))

^:rct/test
(comment
  ;; a plain value where the form takes a pattern, a pattern and a symbol as they are
  (map core-form-rewrite ['(? :or 1 nil (? :any) even?) '(? :not "a") '(? :var x 1)])
  ;=> '[(? :or (? :val 1) (? :val nil) (? :any) even?) (? :not (? :val "a")) (? :var x (? :val 1))]

  ;; ?x where it takes a symbol
  (map #(core-form-rewrite (rewrite-pattern % [matching-var-rewrite]))
       '[(? :var ?x (? :any)) (? :case ?t :a 1 :b (? :any))])
  ;=> '[(? :var x (? :any)) (? :case t :a (? :val 1) :b (? :any))]

  (core-form-rewrite '(? :seq (? :any) 1 (? :term))) ;=> '(? :seq (? :one (? :any)) (? :one (? :val 1)) (? :term))

  ;; :case without a symbol, and one that lacks a pattern, which fails to compile
  (map core-form-rewrite '[(? :case :a 1) (? :case t :a 1 :b)])
  ;=> '[(? :case :a (? :val 1)) (? :case t :a (? :val 1) :b)]

  ;; a variable that is no name
  (rewrite-pattern '(? :var ?_ 1) [matching-var-rewrite core-form-rewrite])
  ;throws=>> {:error/message ":var needs a name, such as ?x"}

  ;; nil when there is nothing to rewrite, and for another form
  (map core-form-rewrite '[(? :or (? :any)) (? :any) (? :val 1) [1]]) ;=> [nil nil nil nil]
  )

(defn set-rewrite
  "Throws an error for set patterns - sets are not supported as patterns."
  [x]
  (when (set? x)
    (throw (ex-info "Sets are not supported as patterns. Use (? :or ...) for alternatives or (? :pred #(contains? #{...} %)) for set membership."
                    {:set x}))))

^:rct/test
(comment
  (set-rewrite #{1}) ;throws=>> {:error/data {:set #{1}}}
  (set-rewrite [1]) ;=> nil
  )

(def ^:private forbidden-var-chars
  "Characters forbidden in matching variable names"
  #"[\?\+\*\!]")

(defn parse-matching-var
  "Parse a quantified variable symbol like ?x?, ?x+, ?x*, ?x+!, ?x*!.
   Variables must start with ? prefix. Var names cannot contain ?, +, *, !.
   Returns map with :sym, :quantifier, :greedy? or nil if not a matching-var."
  [v]
  (when (symbol? v)
    ;; Regex: ? followed by var-name (no forbidden chars), quantifier, optional greedy
    (when-let [[_ base suffix greedy] (re-matches #"\?([^\s\?\+\*\!]+)([\?\+\*])(\!?)" (name v))]
      {:sym (when (not= "_" base) (symbol (str "?" base)))
       :quantifier (case suffix "?" :optional "+" :one-or-more "*" :zero-or-more)
       :greedy? (= "!" greedy)})))

^:rct/test
(comment
  (map parse-matching-var '[?x? ?x+ ?_*!])
  ;=>
  '[{:sym ?x :quantifier :optional :greedy? false}
    {:sym ?x :quantifier :one-or-more :greedy? false}
    {:sym nil :quantifier :zero-or-more :greedy? true}]

  ;; nil without a quantifier or a ? prefix
  (map parse-matching-var '[?x x* 1]) ;=> [nil nil nil]
  )

(defn- repeat-pattern
  "`inner` repeated `min-len` to `max-len` times, or without a limit when nil,
   its elements bound to `sym` when there is one."
  [inner min-len max-len sym greedy?]
  (apply list '? :repeat inner :min min-len :max max-len
         (concat (when sym [:as sym]) (when greedy? [:greedy]))))

(defn matching-var-rewrite
  "Rewrite matching variables:
   - ?x -> (? :var x (? :any))
   - ?_ -> (? :any)
   - ?x? -> (? :optional (? :var x (? :any)))
   - ?x+ -> (? :repeat (? :any) :min 1 :max nil :as x)
   - ?x* -> (? :repeat (? :any) :min 0 :max nil :as x)
   - ?x+!, ?x*! -> same with :greedy
   Throws for another symbol that starts with ?, such as ?x?*.
   Returns nil if not applicable."
  [x]
  (when (symbol? x)
    (let [nm (name x)]
      (when (= \? (first nm))
        (if-let [{:keys [sym quantifier greedy?]} (parse-matching-var x)]
          ;; Quantified var: ?x?, ?x+, ?x*, etc.
          (let [var-sym (when sym (symbol (subs (name sym) 1)))
                inner '(? :any)]
            (case quantifier
              :optional
              (if var-sym
                (list '? :optional (list '? :var var-sym inner))
                (list '? :optional inner))

              (:one-or-more :zero-or-more)
              (repeat-pattern inner (if (= quantifier :one-or-more) 1 0) nil var-sym greedy?)))

          ;; Simple var: ?x or ?_ (must not contain forbidden chars)
          (let [var-name (subs nm 1)]
            (when (or (= "" var-name) (re-find forbidden-var-chars var-name))
              (throw (ex-info (str x " is not a variable") {:symbol x})))
            (if (= "_" var-name)
              '(? :any)
              (list '? :var (symbol var-name) '(? :any)))))))))

^:rct/test
(comment
  ;; ?x binds, ?_ does not
  (map matching-var-rewrite '[?x ?_]) ;=> '[(? :var x (? :any)) (? :any)]
  (map matching-var-rewrite '[?x? ?_?])
  ;=> '[(? :optional (? :var x (? :any))) (? :optional (? :any))]

  ;; ?x+ needs one element, ?x*! none and is greedy, ?_* binds nothing
  (map matching-var-rewrite '[?x+ ?x*! ?_*])
  ;=>
  '[(? :repeat (? :any) :min 1 :max nil :as x)
    (? :repeat (? :any) :min 0 :max nil :as x :greedy)
    (? :repeat (? :any) :min 0 :max nil)]

  ;; nil without ?
  (matching-var-rewrite 'x) ;=> nil

  ;; a ? alone, and a name with a forbidden character
  (matching-var-rewrite '?) ;throws=>> {:error/message "? is not a variable"}
  (matching-var-rewrite '?a!b) ;throws=>> {:error/message "?a!b is not a variable"}
  )

;;-----------------------------------------------------------------------------
;; Extended Matching Variables: (?var :opt1 val1 :opt2 val2 ...)
;;-----------------------------------------------------------------------------

(def var-option-handlers
  "Registry of option handlers for extended matching vars.
   Each handler: (fn [option-value] -> pattern-step-to-chain)
   Users can extend by adding to this atom."
  (atom {}))

(defn register-var-option!
  "Register an option handler for extended matching vars.
   The handler receives the option value and returns a pattern to chain."
  [key handler]
  (swap! var-option-handlers assoc key handler))

;; NOTE: Quoted patterns like '(?x :when odd?) contain symbols, not functions.
;; In CLJ, symbols and fn forms are resolved automatically via resolve-fn.
;; For CLJS or sandboxed evaluation, provide :resolve and :eval-fn options to
;; compile-pattern (e.g., using SCI). See *resolve-sym* and *eval-form* docs.

;; Built-in chain option: :when - adds a predicate check
(register-var-option! :when
                      (fn [pred]
                        (list '? :pred pred)))

;; Built-in chain option: :default - provides default for nil values
(register-var-option! :default
                      (fn [default-val]
                        (check-data ":default" default-val)
                        (list '? :sub (fn [x] (if (nil? x) default-val x)))))

^:rct/test
(comment
  ;; :default replaces nil only
  (map (core->matcher ((@var-option-handlers :default) 42)) [(vmr nil) (vmr 5)])
  ;=>> [{:val 42} {:val 5}]

  ((@var-option-handlers :default) '[?y]) ;throws=>> {:error/message ":default holds a variable"}
  )

;;-----------------------------------------------------------------------------
;; Structural Option Registry
;;-----------------------------------------------------------------------------
;; Structural options repeat the element (vs chain options, which test or change
;; it). Handler signature: (fn [value context] -> pattern), with the context
;; parse-var-context returns, its :inner after the chain options.

(defonce structural-option-handlers* (atom {}))

(defn register-structural-option!
  "Register a structural option. Handler receives [value context] and returns
   the whole pattern."
  [k handler]
  (swap! structural-option-handlers* assoc k handler))

(defn- check-count
  "`n`, the value of option `k`. Throws when it is no count."
  [k n]
  (if (nat-int? n)
    n
    (throw (ex-info (str k " takes a count, got " (pr-str n)) {:option k :value n}))))

;; :skip - consume exactly N elements
(register-structural-option! :skip
                             (fn [n {:keys [inner var-sym min-len optional?]}]
                               (when (or var-sym min-len optional?)
                                 (throw (ex-info ":skip binds nothing and takes exactly N elements, write (?_ :skip N)" {:option :skip})))
                               (repeat-pattern inner (check-count :skip n) n nil false)))

;; :take - limit collection to N elements, implies greedy
(register-structural-option! :take
                             (fn [n {:keys [inner var-sym min-len optional?]}]
                               (when optional?
                                 (throw (ex-info ":take does not go with ?x?, write (?x* :take N)" {:option :take})))
                               (when (< (check-count :take n) (or min-len 0))
                                 (throw (ex-info (str ":take on ?x+ needs at least " min-len ", got " n) {:option :take :value n})))
                               (repeat-pattern inner (or min-len 0) n var-sym true)))

^:rct/test
(comment
  ((@structural-option-handlers* :take) 3 {:inner '(? :any) :var-sym 'x :min-len 1})
  ;=> '(? :repeat (? :any) :min 1 :max 3 :as x :greedy)

  ;; what does not go with them
  ((@structural-option-handlers* :take) "3" {:inner '(? :any)}) ;throws=>> {:error/data {:option :take :value "3"}}
  ((@structural-option-handlers* :take) 3 {:optional? true}) ;throws=>> {:error/data {:option :take}}
  ((@structural-option-handlers* :take) 0 {:min-len 1}) ;throws=>> {:error/message ":take on ?x+ needs at least 1, got 0"}
  ((@structural-option-handlers* :skip) 3 {:var-sym 'x}) ;throws=>> {:error/data {:option :skip}}
  )

(declare default-rewrite-rules)

(defn- apply-chain-options
  "`base` followed by the pattern of each option, in order."
  [base opt-pairs]
  (if (seq opt-pairs)
    (apply list '? :-> base (map (fn [[k v]] (rewrite-pattern ((get @var-option-handlers k) v) default-rewrite-rules)) opt-pairs))
    base))

^:rct/test
(comment
  (apply-chain-options '(? :any) [[:when 'odd?]]) ;=> '(? :-> (? :any) (? :pred odd?))

  ;; the sugar a handler returns, rewritten
  (with-redefs [var-option-handlers (atom {:matches identity})]
    (apply-chain-options '(? :any) [[:matches '[?a]]]))
  ;=> '(? :-> (? :any) (? :seq (? :one (? :var a (? :any))) (? :term)))

  (apply-chain-options '(? :any) nil) ;=> '(? :any)
  )

(defn- structural-option? [k]
  (contains? @structural-option-handlers* k))

(defn- chain-option? [k]
  (contains? @var-option-handlers k))

(defn- var-option-pairs
  "The [option value] pairs of `opts`. Throws on an option neither
   registry knows, or on one with no value."
  [opts]
  (let [pairs (partition-all 2 opts)]
    (doseq [[k :as pair] pairs]
      (cond
        (not (or (structural-option? k) (chain-option? k)))
        (throw (ex-info (str "Unknown variable option " (pr-str k)) {:option k}))

        (= 1 (count pair))
        (throw (ex-info (str "Variable option " k " has no value") {:option k}))))
    pairs))

^:rct/test
(comment
  (var-option-pairs [:when 'odd? :take 2]) ;=> '[[:when odd?] [:take 2]]

  (var-option-pairs [:whne 'pos?])
  ;throws=>> {:error/message "Unknown variable option :whne"}

  (var-option-pairs [:take 2 :when])
  ;throws=>> {:error/message "Variable option :when has no value"}
  )

(defn- parse-var-context
  "What `fst`, a variable or the pattern it was rewritten to, matches:
   {:var-sym symbol, :inner pattern}, with :optional? for ?x?, or :min-len,
   :max-len and :greedy? for ?x* and ?x+. nil for anything else."
  [fst]
  (let [ptn (or (when (not= '? fst) (matching-var-rewrite fst)) fst)]
    (when (core-pattern? ptn)
      (let [[_ t arg & more] ptn]
        (case t
          :any      {:inner ptn}
          :var      {:var-sym arg :inner (first more)}
          :optional (some-> (parse-var-context arg) (assoc :optional? true))
          :repeat   (let [{:keys [min max as greedy]} (repeat-options more)]
                      {:var-sym as :inner arg :min-len min :max-len max :greedy? greedy})
          nil)))))

^:rct/test
(comment
  ;; a variable, ?_ binding nothing
  (map parse-var-context '[?x ?_ ?x? ?x+!])
  ;=>
  '[{:var-sym x :inner (? :any)} {:inner (? :any)} {:var-sym x :inner (? :any) :optional? true}
    {:var-sym x :inner (? :any) :min-len 1 :max-len nil :greedy? true}]

  ;; the pattern a rule rewrote it to
  (parse-var-context '(? :var x (? :val 1))) ;=> '{:var-sym x :inner (? :val 1)}

  ;; nil for anything else
  (map parse-var-context '[(? :map) (? :optional (? :val 1)) foo]) ;=> [nil nil nil]
  )

(defn extended-var-rewrite
  "Rewrite extended var forms (?var :opt val ...) to patterns.
   Only a list whose first element is itself written as a variable symbol is
   one. A list that starts with any other pattern, an extended variable or a
   core form included, is a sequence pattern, as the vector with the same
   elements.
   Chain options (:when, :default) apply to the value, for ?x* and ?x+ to each
   element. With no element, ?x? starts at its :default. At most one structural
   option (:take, :skip) then repeats it.
   Throws on an unknown option or one with no value.
   Returns nil if not applicable."
  [form]
  (when (extended-var? form)
    (when-let [ctx (parse-var-context (first form))]
      (let [{structural true chain false} (group-by
                                            (comp structural-option? first)
                                            (var-option-pairs (rest form)))
            {:keys [var-sym inner optional? min-len max-len greedy?] :as ctx}
              (update ctx :inner apply-chain-options chain)
            [[k v] & more] structural
            bound #(cond->> % var-sym (list '? :var var-sym))
            defaulted (drop-while #(not= :default (first %)) chain)]
        (when more
          (throw (ex-info (str "Options "
                               (pr-str (map first structural))
                               " do not go together")
                          {:options structural})))
        (cond k ((get @structural-option-handlers* k) v ctx)
              min-len (repeat-pattern inner min-len max-len var-sym greedy?)
              optional? (apply list
                          '?
                          :optional
                          (bound inner)
                          (when (seq defaulted)
                            [(bound (apply-chain-options '(? :any)
                                                         defaulted))]))
              :else (bound inner))))))

^:rct/test
(comment
  ;; a var with chain options
  (extended-var-rewrite '(?a :when odd?)) ;=> '(? :var a (? :-> (? :any) (? :pred odd?)))

  ;; on ?x?, ?x* and with :take, they apply to each element
  (map extended-var-rewrite '[(?a? :when odd?) (?a+ :when odd?) (?a* :when odd? :take 3)])
  ;=>
  '[(? :optional (? :var a (? :-> (? :any) (? :pred odd?))))
    (? :repeat (? :-> (? :any) (? :pred odd?)) :min 1 :max nil :as a)
    (? :repeat (? :-> (? :any) (? :pred odd?)) :min 0 :max 3 :as a :greedy)]

  ;; ?x? with a :default: with no element, the options before it do not run
  (map #((compile-pattern %) (vmr [])) '[[(?a? :when odd? :default 2)] [(?a? :default 2 :when odd?)]])
  ;=>> [{:val [] :vars {'a 2}} failure?]

  ;; no var to bind
  (extended-var-rewrite '(?_ :skip 2)) ;=> '(? :repeat (? :any) :min 2 :max 2)

  (extended-var-rewrite '(?_* :take 1 :take 2)) ;throws=>> {:error/data {:options [[:take 1] [:take 2]]}}

  ;; nil for what is not a var form
  (map extended-var-rewrite '[?x (foo bar)]) ;=> [nil nil]
  )

^:rct/test
(comment
  (= ((rule ((?f :when symbol?) ?x) [?f ?x]) '(inc 1)) '[inc 1])
  ;=> true
  (= (rewrite-pattern '((?x :when odd?) ?y) default-rewrite-rules)
     '(?
       :seq
       (? :one (? :var x (? :-> (? :any) (? :pred odd?))))
       (? :one (? :var y (? :any)))
       (? :term)))
  ;=> true
  (= (:vars ((compile-pattern '((?x :when odd?) :default 5))
              (vmr '(3 :default 5))))
     '{x 3})
  ;=> true
)

;;-----------------------------------------------------------------------------
;; Pattern Compilation (Phase 2)
;;-----------------------------------------------------------------------------

(defn core->matcher
  "Compile a core pattern to a matcher.
   Expects only (? :type ...) core patterns (use rewrite-pattern first for syntax sugar)."
  [ptn]
  (let [x (walk-patterns core->matcher ptn)]
    (if (core-pattern? x)
      (or (rule-of core-rule x)
          (throw (ex-info "Failed to compile core pattern" {:pattern x})))
      x)))

^:rct/test
(comment
  ;; compiles nested core patterns, keeps literals such as map keys
  ((core->matcher '(? :map :a (? :var x (? :any)))) (vmr {:a 5})) ;=>> {:vars {'x 5}}
  )

;;=============================================================================
;; SECTION 4: Public API
;;=============================================================================

(def default-rewrite-rules
  "Default rewrite rules for pattern compilation.
   Order matters: more specific rules (extended-var) before general (matching-var)."
  [extended-var-rewrite
   matching-var-rewrite
   map-rewrite
   vector-rewrite
   list-rewrite
   core-form-rewrite
   set-rewrite])

(defn- limit-steps
  "`m`, failing with :pattern when a match takes more than `max-steps`, also
   where it runs inside another pattern: it has no ::start, which would run `m`
   without the limit."
  [m max-steps]
  (with-meta (fn [mr]
               (let [steps (volatile! max-steps)]
                 (try (binding [*steps* steps] (m mr))
                      (catch #?(:cljs ExceptionInfo
                                :default clojure.lang.ExceptionInfo)
                        e
                        (if (identical? steps (::steps (ex-data e)))
                          (fail (ex-message e) :pattern nil)
                          (throw e))))))
    (dissoc (meta m) ::start)))

^:rct/test
(comment
  (= (let [m (compile-pattern '(? :or [?a ?r*]) {:max-steps 5})
           r ((mor [m wildcard]) (vmr (vec (range 2000))))]
       [(failure? r) (count (:vars r))])
     [false 0])
  ;=> true
  (= (let [m (compile-pattern '(? :or [?a ?r*] [?a]) {:max-steps 5})
           r ((compile-pattern (list '? :or m '(? :any)))
               (vmr (vec (range 40))))]
       [(failure? r) (:vars r)])
     [false {}])
  ;=> true
  (= (let [m (compile-pattern '(? :or [?a ?r*] [?a]) {:max-steps 5})
           r ((compile-pattern (list '? :case 'k :small m :other '(? :any)))
               (vmr (vec (range 40))))]
       [(failure? r) (:vars r)])
     [false '{k :other}])
  ;=> true
)

(defn- stack-exhausted?
  "Whether `e` itself, not a cause of it, is the platform's stack exhaustion."
  [e]
  #?(:clj (instance? StackOverflowError e)
     :cljs (and (instance? js/Error e)
                ;; the names and texts of the JS engines
                (contains? #{"RangeError" "InternalError"} (.-name e))
                (boolean (re-find #"call stack|too much recursion"
                                  (str (.-message e)))))
     :default (instance? System.InsufficientExecutionStackException e)))

(defn- within-stack
  "What `f` returns. Throws an ExceptionInfo when it exhausts the stack: `what`
   is nested too deep. An evaluator may wrap the exhaustion in an exception of
   its own, so the causes count too. Anything else `f` throws passes as it is."
  [what f]
  (try (f)
       (catch #?(:clj Throwable
                 :cljs :default
                 :default Exception)
         e
         (throw (if (some stack-exhausted?
                          (take-while some? (iterate ex-cause e)))
                  (ex-info (str what " is nested too deep") {} e)
                  e)))))

(defn compile-pattern
  "Compile a pattern through two phases:
   1. Rewrite: Transform syntax sugar to core (? :type ...) patterns
   2. Compile: Build matcher functions from core patterns

   A pattern nested too deep for the stack, a fn form in it included, fails to
   compile as an invalid one does: its matcher always fails, see
   `compile-failure`. A :schema that is none, or is nested too deep, throws an
   ExceptionInfo.
   The length of a pattern does not matter: a flat run of optional or repeated
   items, however long, does not exhaust the stack when it matches. What a
   predicate or lazy data throws during a match, an assertion included,
   reaches the caller unchanged.

   Options (optional second argument):
     :rules   - additional rewrite rules run BEFORE defaults (separate pass)
     :only    - use only these rules, ignoring defaults
     :schema  - what the data may contain, see sg.flybot.lasagna.pattern/match-fn
     :resolve - custom symbol resolver (fn [sym] -> var-or-value)
     :eval-fn - custom form evaluator (fn [form] -> value)
     :opaque  - (fn [v]) flags the values a match does not look into.
                Each variable under one binds an Unknown, and the result's
                :opaque holds the value by its path. A test of one fails
                with :opaque, as do a test of an Unknown and :not of a match
                that met one. :or takes any match over that failure.
     :max-steps - the steps through sequences a match may take. One that
                needs more fails with :pattern.
   The :resolve and :eval-fn options enable:
   - Sandboxed evaluation for security (e.g., using SCI)
   - CLJS compatibility (provide SCI's resolve/eval)
   - Custom symbol lookup from a registry

   Examples:
     (compile-pattern '{:name ?n :age ?_})
     ; Returns a matcher that extracts :name into variable 'n

     ;; With schema validation
     (compile-pattern '{:name ?n} {:schema {:name :string}})

     ;; With custom resolver/evaluator (e.g., SCI for security/CLJS)
     (compile-pattern '(? :pred odd?)
                      {:resolve sci/resolve :eval-fn sci/eval})"
  ([ptn] (compile-pattern ptn nil))
  ([ptn {:keys [rules only schema resolve eval-fn opaque max-steps]}]
   (let [schema (within-stack "The schema"
                              #(some-> schema
                                       schema/get-schema-info))]
     (try
       (within-stack
         "The pattern"
         (fn []
           (let [rewritten
                   (cond only (rewrite-pattern ptn only)
                         rules (-> ptn
                                   (rewrite-pattern rules) ; custom rules first
                                   (rewrite-pattern default-rewrite-rules)) ; then defaults
                         :else (rewrite-pattern ptn default-rewrite-rules))
                 checked (schema/check-pattern! rewritten
                                                schema
                                                core-pattern?
                                                (or opaque (constantly false)))]
             (binding [*resolve-sym* (or resolve *resolve-sym*)
                       *eval-form* (or eval-fn *eval-form*)
                       *opaque* (or opaque *opaque*)]
               (let [m (core->matcher checked)]
                 (when-not (value-matcher? m)
                   (throw (ex-info (str "Not a pattern: " (pr-str ptn))
                                   {:pattern ptn})))
                 (cond-> m
                   schema (schema/wrap-with-schema-filter schema failure?)
                   max-steps (limit-steps max-steps)))))))
       (catch #?(:cljs ExceptionInfo
                 :default clojure.lang.ExceptionInfo)
         e
         (let [f (fail (ex-message e)
                       (if (::schema/undeclared (ex-data e)) :schema :pattern)
                       nil)]
           (with-meta (constantly f) {::compile-failure f})))))))

^:rct/test
(comment
  ;; rewrites with the default rules, then compiles
  ((compile-pattern '{:user {:name ?n} :tags [?t ?more*]}) (vmr {:user {:name "A"} :tags [:a :b]}))
  ;=>> {:vars {'n "A" 't :a 'more [:b]}}

  ;; data in a form stays as written: a default, a value and a :case key
  (map (fn [[p v]] (:vars ((compile-pattern p) (vmr v))))
       '[[{:a (?x :default [])} {}] [{:a (?x :default {:b #{1}})} {}]
         [(? :var x (? :val {:b [1]})) {:b [1]}] [(? :case k {:b 1} (? :any)) 1]])
  ;=> '[{x []} {x {:b #{1}}} {x {:b [1]}} {k {:b 1}}]

  ;; :rules run before the default rules
  ((compile-pattern '(not-nil ?n) {:rules [(fn [x] (when (and (seq? x) (= 'not-nil (first x)))
                                                     (list (second x) :when some?)))]})
   (vmr "hello"))
  ;=>> {:vars {'n "hello"}}

  ;; :only replaces the default rules
  ((compile-pattern 'foo {:only [(fn [x] (when (= x 'foo) '(? :val 42)))]}) (vmr 42)) ;=>> {:val 42}

  ;; :resolve resolves the symbols of the pattern
  ((compile-pattern '(? :pred big?) {:resolve {'big? #(> % 10)}}) (vmr 11)) ;=>> {:val 11}

  ;; :schema trims the result
  ((juxt :val :vars) ((compile-pattern '{:name ?n} {:schema {:name :string}})
                      (vmr {:name "A" :age 30})))
  ;=> [{:name "A"} '{n "A"}]

  ;; a list pattern on a map gives a vector when :default replaces an entry
  ((juxt :val :vars) ((compile-pattern '[(?x :default 0) ?_*]
                                       {:schema (schema/union-of [{:a :number} (schema/seq-of (schema/union-of [:number {:a :number}]))])})
                      (vmr {:a 1})))
  ;=> '[[0] {x 0}]

  ;; the function of a :sub meets what its pattern reads of a lookup
  (let [schema (schema/union-of [:string (schema/info {:type :map :child-schema (constantly :number)})])
        lookup (reify clojure.lang.ILookup (valAt [_ _] 1) (valAt [_ _ _] 1))]
    (:val ((compile-pattern (list '? :sub '(? :map :a (? :any)) identity) {:schema schema}) (vmr lookup))))
  ;=> {:a 1}

  ;; an invalid pattern fails with :schema for an undeclared key, else :pattern
  (map #(:matcher-type ((compile-pattern % {:schema {:name :string}}) (vmr {})))
       ['{:age ?a} '[?n]])
  ;=> [:schema :pattern]

  ;; :max-steps stops a match that tries too many lengths, under :not too
  (map #(:reason ((compile-pattern % {:max-steps 60}) (vmr (range 40)))) '[[?a ?r*] (? :not [?a ?r*]) [?a ?_ :end]])
  ;=> ["The match takes too many steps" "The match takes too many steps" "Predicate fail"]

  ;; a literal is no pattern on its own
  (map #(:reason (compile-failure (compile-pattern %))) [nil "a"])
  ;=> ["Not a pattern: nil" "Not a pattern: \"a\""]

  ;; a variable bound twice: a difference in :pw, which no place declares, does
  ;; not show, one in :n does
  (let [m (compile-pattern '{:a ?x :b ?x} {:schema {:a {:n :number} :b {:n :number}}})]
    (map #(:vars (m (vmr %))) [{:a {:n 1 :pw "s"} :b {:n 1 :pw "t"}} {:a {:n 1} :b {:n 2}}]))
  ;=> '[{x {:n 1}} nil]

  ;; a variable is trimmed by the schema of the place that bound it
  (let [m (compile-pattern '(? :or {:member {:u ?u}} {:admin {:u ?u}})
                           {:schema {:member {:u {:name :string}}
                                     :admin  {:u {:name :string :secret :string}}}})]
    (map #(:vars (m (vmr {% {:u {:name "ann" :secret "pw"}}}))) [:member :admin]))
  ;=> '[{u {:name "ann"}} {u {:name "ann" :secret "pw"}}]

  ;; :opaque records a value it flags by its path, and binds an Unknown to
  ;; each variable under it
  (let [r ((compile-pattern '[{:a {:b ?x}} {:a ?y}] {:opaque :error}) (vmr [{:error 1} {:a 2}]))]
    [(:val r) (update (:vars r) 'x unknown?) (:opaque r)])
  ;=> [[{:error 1} {:a 2}] '{x true y 2} {[0] {:error 1}}]

  ;; also when the schema trims the value before the match
  (:opaque ((compile-pattern '[?x ?more*] {:schema (schema/info {:type :seq :positional? true :child-schema {0 :number 1 :string}}) :opaque :error}) (vmr [1 {:error 1}])))
  ;=> {[1] {:error 1}}
  )

^:rct/test
(comment
  (= (let [m (compile-pattern (vec (repeat 20000 '?_?)))]
       (try (let [r (m (vmr []))]
              (if (failure? r) [:failure (:matcher-type r)] [:match (:val r)]))
            (catch Throwable t [:thrown (.getName (class t))])))
     [:match []])
  ;=> true
  (= (let [m (compile-pattern (vec (repeat 20000 '?_*)))]
       (try (let [r (m (vmr []))]
              (if (failure? r) [:failure (:matcher-type r)] [:match (:val r)]))
            (catch Throwable t [:thrown (.getName (class t))])))
     [:match []])
  ;=> true
  (= (try (let [r ((compile-pattern
                     {:a (list '?
                               :pred
                               (fn [_] (throw (StackOverflowError. "boom"))))})
                    (vmr {:a 1}))]
            (if (failure? r) [:failure (:matcher-type r)] [:match (:val r)]))
          (catch Throwable t [:thrown (.getName (class t)) (ex-message t)]))
     [:thrown "java.lang.StackOverflowError" "boom"])
  ;=> true
)

(defn compile-failure
  "The failure of `m` when compile-pattern could not compile its pattern,
   else nil."
  [m]
  (::compile-failure (meta m)))

^:rct/test
(comment
  (map #(:matcher-type (compile-failure (compile-pattern % {:schema {:a :string}}))) ['{:a ?a} '{:b ?b}])
  ;=> [nil :schema]
  )

(defn restrict-vars
  "Trim each variable in `vars` to the schema that `result`, the match that
   bound it, recorded for it. A compiled matcher trims plain data already;
   call this once the collections a variable holds are realized."
  [vars result]
  (schema/filter-vars-by-schema vars (::schema/var-schemas (meta result))))

^:rct/test
(comment
  ;; with the schemas the match recorded
  (let [result ((compile-pattern '{:posts ?all} {:schema {:posts (schema/seq-of {:id :number})}})
                (vmr {:posts []}))]
    (restrict-vars '{all [{:id 1 :views 10}]} result))
  ;=> '{all [{:id 1}]}
  )

;;-----------------------------------------------------------------------------
;; Rule: Pattern → Template Transformation
;;-----------------------------------------------------------------------------

(defn substitute-template
  "Replace ?vars in template with bound values from vars map.
   Handles quantifier suffixes (?x*, ?x+, ?x?) by stripping them.
   Variables not found in vars are left unchanged."
  [template vars]
  (walk/postwalk
   (fn [x]
     (if (variable? x)
       (let [nm (name x)
             ;; Strip ? prefix and any quantifier suffix
             base (if-let [[_ b] (re-matches #"\?([^\s\?\+\*\!]+)[\?\+\*]?\!?" nm)]
                    b
                    (subs nm 1))
             var-sym (symbol base)]
         (get vars var-sym x))
       x))
   template))

^:rct/test
(comment
  ;; strips a quantifier, leaves an unbound var
  (substitute-template '[?x ?rest* ?z] {'x 1 'rest [2]}) ;=> '[1 [2] ?z]
  )

(defmacro rule
  "Create a transformation rule: pattern → template.

   Returns a function that:
   - On match: returns template with ?vars substituted
   - On no match: returns nil

   Can be used for:
   1. Runtime data transformation
   2. Compile-time pattern rewriting (via :rules option in compile-pattern)

   Examples:
     ;; Algebraic simplification
     (def double-to-add (rule (* 2 ?x) (+ ?x ?x)))
     (double-to-add '(* 2 5))  ;=> (+ 5 5)
     (double-to-add '(* 3 5))  ;=> nil

     ;; Sequence transformation
     (def rotate (rule [?first ?rest*] [?rest* ?first]))
     (rotate '(a b c))  ;=> ((b c) a)  ; note: ?rest* is a list

     ;; Custom pattern syntax (compile-time rewriting)
     (def not-nil (rule (not-nil ?x) (?x :when some?)))
     (compile-pattern '{:name (not-nil ?n)} {:rules [not-nil]})"
  [pattern template]
  `(let [matcher# (compile-pattern '~pattern)]
     (fn [data#]
       (let [result# (matcher# (vmr data#))]
         (when-not (failure? result#)
           (substitute-template '~template (:vars result#)))))))

^:rct/test
(comment
  ((rule (* 2 ?x) (+ ?x ?x)) '(* 2 5)) ;=> '(+ 5 5)
  ((rule (* 2 ?x) (+ ?x ?x)) '(* 3 5)) ;=> nil
  )

(defn apply-rules
  "Apply rules recursively throughout a data structure (bottom-up).
   Each node is replaced by what the first matching rule returns. A rule
   matches when it returns anything other than nil, false included; only nil
   means no match.
   Returns the fully transformed structure."
  [rules data]
  (walk/postwalk #(rewrite-node rules %) data))

^:rct/test
(comment
  ;; bottom-up, the first rule that matches a node wins
  (apply-rules [(rule (* 2 ?x) (+ ?x ?x)) (rule (+ 0 ?x) ?x)] '(+ 0 (* 2 y))) ;=> '(+ y y)
  )

^:rct/test
(comment
  (= (apply-rules [(rule (id ?x) ?x)] '[(id false) (id 1)]) [false 1])
  ;=> true
  (= (apply-rules [(rule (and ?x false) false)] '(and a false)) false)
  ;=> true
  (= (rewrite-pattern '[(never ?x) 1] [(rule (never ?x) false)]) [false 1])
  ;=> true
)

(defmacro match-fn
  "Create a pattern-matching function.
   Returns body result on match, MatchFailure on failure.

   Pattern syntax:
     ?x       - Bind to symbol x
     ?_       - Wildcard (no binding)
     ?x?      - Optional (0-1)
     ?x* ?x+  - Zero/one-or-more (lazy)
     ?x*! ?x+!- Zero/one-or-more (greedy)
     {}       - Map pattern
     []       - Sequence pattern

   Pagination (sequence patterns):
     (?x* :take N)  - Take up to N elements (greedy)
     (?_ :skip N)   - Skip exactly N elements
     NOTE: Add ?_* at end to consume remaining elements

   Variable options:
     (?x :when pred)    - Constrained match
     (?x :default val)  - Default for nil, and for the missing element of ?x?
     NOTE: on ?x* and ?x+ they apply to each element, and the first one that
           fails :when ends the run. To validate the collection, use body:
           (when (pred ?x) ?x)

   Compile options (optional third argument):
     :rules   - custom rewrite rules (prepended to defaults)
     :only    - use only these rules, ignoring defaults
     :schema  - what the data may contain, see sg.flybot.lasagna.pattern/match-fn
     :resolve - custom symbol resolver (fn [sym] -> value)
     :eval-fn - custom form evaluator (fn [form] -> value)
     :opaque  - (fn [v]) flags the values a match does not look into,
                see compile-pattern

   Special binding: $ is bound to the matched/transformed value.
   Every symbol of the body other than $ and the variables of the pattern means
   what it means where the form is written.

   Examples:
     ((match-fn {:a ?a :b ?b} (+ ?a ?b)) {:a 1 :b 2})  ;=> 3
     ((match-fn [?first ?rest*] ?rest) [1 2 3])        ;=> (2 3)
     ((match-fn {:a ?x} (assoc $ :sum ?x)) {:a 1 :b 2});=> {:a 1 :b 2 :sum 1}
     ((match-fn [(?_ :skip 2) (?page* :take 3) ?_*] ?page) [1 2 3 4 5 6 7]) ;=> [3 4 5]

     ;; With schema validation
     ((match-fn {:name ?n} ?n {:schema {:name :string}}) {:name \"alice\"}) ;=> \"alice\"

     ;; With custom rules
     (let [not-nil (rule (not-nil ?x) (?x :when some?))]
       ((match-fn {:name (not-nil ?n)} ?n {:rules [not-nil]}) {:name \"bob\"})) ;=> \"bob\""
  ([pattern body] `(match-fn ~pattern ~body {}))
  ([pattern body opts]
   (let [;; Collect all variable bindings from pattern
         vars (atom #{})
         _ (walk/postwalk
             (fn [x]
               (when (variable? x)
                 (let [nm (name x)
                       ;; Strip prefix ? and any suffix quantifiers
                       base (if-let [[_ b] (re-matches
                                             #"\?([^\s\?\+\*\!]+)[\?\+\*]?\!?"
                                             nm)]
                              b
                              (subs nm 1))]
                   (when (and (not= "_" base)
                              (not (re-find forbidden-var-chars base)))
                     (swap! vars conj (symbol base)))))
               x)
             pattern)
         var-syms @vars
         ;; a generated name, which the body cannot mean
         vars-sym (gensym "vars")
         ;; Create let bindings: ?x -> (get vars 'x)
         bindings (vec (mapcat (fn [s] [(symbol (str "?" s))
                                        `(get ~vars-sym '~s)])
                         var-syms))]
     `(let [matcher# (compile-pattern '~pattern ~opts)]
        (fn [data#]
          (let [result# (matcher# (vmr data#))]
            (if (failure? result#)
              result#
              (let [~'$ (:val result#)
                    ~vars-sym (:vars result#)
                    ~@bindings]
                ~body))))))))

^:rct/test
(comment
  ;; binds $ to the matched value, here trimmed by the schema
  ((match-fn {:a ?x} [$ ?x] {:schema {:a :number}}) {:a 1 :b 2}) ;=> [{:a 1} 1]

  ;; a condition on a map gets only what the schema declares, and a default may replace a map
  ((match-fn (?x :when #(= {:a 1} %)) ?x {:schema {:a :number}}) {:a 1 :b 2}) ;=> {:a 1}
  ((match-fn {:m (?m :default {:a 0 :b 0})} ?m {:schema {:m {:a :number}}}) {:m nil}) ;=> {:a 0}

  ;; a quantified var binds under its name
  ((match-fn [?a ?_ ?rest*] [?a ?rest]) [1 2 3 4]) ;=> [1 [3 4]]

  ;; a failure as is
  ((match-fn {:a ?a} ?a) "not a map") ;=>> failure?
  )

^:rct/test
(comment
  (= (let [vars 10] ((match-fn [?_ ?_] vars) [1 2])) 10)
  ;=> true
  (= (let [vars 10] ((match-fn {:a ?a} [vars ?a]) {:a 1})) [10 1])
  ;=> true
  (= ((match-fn [?x ?y] ((match-fn [?x] [?x ?y]) [3])) [1 2]) [3 2])
  ;=> true
)
