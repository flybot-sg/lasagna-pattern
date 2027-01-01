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

(defn fail
  "Create a failure with given reason, matcher type, and value.
   A `reason` {::schema/refused text}, as the function of an :update may give
   it reduced, says that the schema does not allow the pattern for this value:
   the failure has the reason `text` and the type :pattern, whatever `mt` is."
  {:examples {["why" :update nil] (MatchFailure. "why" :update [] nil 0)
              [nil :update nil] (MatchFailure. nil :update [] nil 0)
              ;; another map is a reason as any other
              [{:a 1} :update nil] (MatchFailure. {:a 1} :update [] nil 0)
              ;; refused by the schema, known only at match time
              [{::schema/refused "no lookup by key"} :update nil]
                (MatchFailure. "no lookup by key" :pattern [] nil 0)
              ["why" :val 1 [:a] 2] (MatchFailure. "why" :val [:a] 1 2)}}
  ([reason mt value]
   (if-let [refused (when (map? reason) (::schema/refused reason))]
     (MatchFailure. refused :pattern [] value 0)
     (MatchFailure. reason mt [] value 0)))
  ([reason mt value path depth] (MatchFailure. reason mt path value depth)))

(defn deeper-failure
  "Return the failure with greater depth (got further before failing)"
  [f1 f2]
  (cond
    (nil? f1) f2
    (nil? f2) f1
    (> (:depth f1) (:depth f2)) f1
    :else f2))

(defn nest-failure
  "Add path segment and increment depth for nested matching"
  [failure segment]
  (-> failure
      (update :path #(into [segment] %))
      (update :depth inc)))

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

(defn vapply
  "apply `f` to a `mr`'s `:val`"
  [mr f]
  (-fapply mr (comp f :val)))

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

(defn- bind-with-meta
  "`result` with `sym` bound to `v`, or a failure, as -bind gives it. Keeps the
   metadata of `result`, as what `note-kept` noted."
  {:examples {[(with-meta (vmr 1) {:m 1}) 'a 2] (comp (partial = {:m 1}) meta)
              [(vmr 1) 'b 2] (vmr 1 '{b 2})
              [(vmr 1 '{a 3}) 'a 2] (fail "binding conflict for 'a'" :bind 1)}}
  [result sym v]
  (let [bound (-bind result sym v)]
    (if (failure? bound) bound (with-meta bound (meta result)))))

(defn- bind-or-unknown
  "`result`, of a match run without its opaque values, with `sym` bound to
   `v`, or to an Unknown when the match met one, and `opaque` merged back in."
  [result opaque sym v]
  (restore-opaque (bind-with-meta result sym (unknown-or (:opaque result) v))
                  opaque))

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

(defn mpred
  "a matcher if `pred` on mr's `:val` success"
  [pred]
  (matcher :pred
           (fn [{:keys [val] :as mr}]
             (if (pred val)
               mr
               (fail "Predicate fail" :val val)))
           ::tests? true))

(defn mval
  "a matcher that succeeds when mr's value equals v"
  [v]
  (mpred #(= % v)))

(def wildcard
  "A matcher that matches anything"
  (matcher :wildcard identity))

(defn msub
  "substitute mr's `:val` with `f` applies to it"
  [f]
  (matcher :sub #(vapply % f)))

(defn mf
  "A matcher that applies `f` to the full match result (not just :val).
   `f` receives the mr and its return value becomes the new :val.
   Use msub when you only need to transform :val."
  [f]
  (matcher :f #(-fapply % f)))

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

(defn mcase
  "a matcher tests `kv-matchers`, a key to a matcher, as mor tests its
   matchers, and binds to `sym` the key of the one it takes"
  [kv-matchers sym]
  (let [ks (vec (take-nth 2 kv-matchers))
        ms (vec (take-nth 2 (rest kv-matchers)))]
    (matcher :case (fn [mr]
                     (let [[i result] (first-match ms mr)]
                       (if i
                         (restore-opaque (cond-> result
                                           sym (bind-with-meta sym (ks i)))
                                         (:opaque mr))
                         (or result
                             (fail "no matchers matched" :case (:val mr))))))
             ::under ms
             ::binds sym)))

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

(defn- note-kept
  "`result`, what a matcher gave for the value `original`, with a note in its
   metadata that `kept` stands for `original` in the $ of what holds it. `kept`
   differs from the value of `result` where that has another kind or a key more,
   though the pattern only read the value."
  {:examples {[(vmr 1) "a" "b"]
                (comp (partial = {::kept {:of "a" :as 1 :is "b"}}) meta)}}
  [result original kept]
  (vary-meta result assoc ::kept {:of original :as (:val result) :is kept}))

(defn- matched-value
  "What stands for `original` in what holds it, after it matched as `result`:
   what `note-kept` noted, else the value of `result`. A note about another
   original, or about another value than `result` has now, does not count."
  {:examples {[(vmr 1) 2] 1
              [(vmr nil) 2] nil
              ;; only read
              [(note-kept (vmr 1) "a" "a") "a"] "a"
              ;; changed after it was read
              [(assoc (note-kept (vmr 1) "a" "a") :val 3) "a"] 3
              ;; the note is about another original
              [(note-kept (vmr 1) "a" "a") "b"] 1}}
  [result original]
  (let [{:keys [of as is]} (::kept (meta result))]
    (if (and (identical? of original) (identical? as (:val result)))
      is
      (:val result))))

(defn- kept-map
  "What stands for `m` after its values matched as `matched` tells, a seq of
   [key value what-stands-for-it]: `m` itself when they were only read, a
   missing key included, else `m` with the changed ones. For an ILookup that is
   no map, a map of all the keys then, marked as `mmap` marks its own."
  {:examples {[{:a 1} []] {:a 1}
              ;; a missing key that was only read
              [{:a 1} [[:a 1 1] [:b nil nil]]] {:a 1}
              ;; and one with a new value
              [{:a 1} [[:a 1 1] [:b nil 0]]] {:a 1 :b 0}
              ;; no map
              ["ab" [[0 "a" "a"]]] "ab"
              ["ab" [[0 "a" "a"] [1 "b" "c"]]] {0 "a" 1 "c"}}}
  [m matched]
  (let [changed (remove (fn [[_ v kept]] (identical? v kept)) matched)
        put (fn [acc [k _ kept]] (assoc acc k kept))]
    (cond (empty? changed) m
          (map? m) (reduce put m changed)
          :else (reduce put (with-meta {} {::schema/looked-up m}) matched))))

;;## Map matcher
(defn mmap
  "A matcher that matches on `matcher-map`, a map of keys to matchers.
   Supports maps and ILookup implementations (for lazy data sources).
   For maps: preserves unmatched keys in :val (passthrough semantics).
   For ILookup: returns only matched keys (can't enumerate all keys), in a map
   with the ILookup as ::schema/looked-up in its metadata: where the schema
   declares a list, its trim then keeps the items looked up under their keys,
   and can ask the ILookup where an item stands.
   In the $ of a sequence around it, a map or ILookup that was only read stays
   as it was, also without a key it does not have."
  [matcher-map]
  (matcher
    :map (fn [mr]
           (let [m (:val mr)]
             (if-not #?(:cljs (satisfies? ILookup m)
                        :default (instance? clojure.lang.ILookup m))
               (fail (str "expected map, got " (pr-str (type m))) :map m)
               (let [[result matched]
                       (reduce
                         (fn [[mr' matched] [k mch]]
                           (let [v (get m k)
                                 result (mch (vmr v))
                                 merged
                                   (if (failure? result)
                                     result
                                     (merge-vars
                                       (update mr' :val assoc k (:val result))
                                       (nest-opaque result k)))]
                             (if (failure? merged)
                               (reduced [(nest-failure merged k)])
                               [merged
                                (conj matched
                                      [k v (matched-value result v)])])))
                         ;; For maps: preserve unmatched keys (passthrough)
                         ;; For ILookup: start with empty map (can't enumerate)
                         [(if (map? m)
                            mr
                            (assoc mr
                              :val (with-meta {} {::schema/looked-up m}))) []]
                         matcher-map)]
                 (if (failure? result)
                   result
                   (note-kept result m (kept-map m matched)))))))
    ::under (vals matcher-map)))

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

(defn- match-element
  "`zmr` after `child` matched `v`, the element at its zipper, with the zipper
   `next-zip` returns for what stands for `v` then, see `matched-value`. A
   failure and an opaque value hold the index of the element."
  [zmr child v next-zip]
  (let [zip (:val zmr)
        result (child (assoc (without-opaque zmr) :val v))
        merged (if (failure? result)
                 result
                 (-> zmr
                     (assoc :val (next-zip (matched-value result v)))
                     (merge-vars (cond-> result
                                   (:opaque result) (nest-opaque (index-of
                                                                   zip))))))]
    (cond-> merged (failure? merged) (nest-failure (index-of zip)))))

(defn- same-items?
  "Whether `a` and `b` are vectors that hold the very same items, as a map
   entry and a vector made of it. Does not look into the items."
  {:examples {[[:a nil] [:a nil]] true
              [[] []] true
              [[:a] [:b]] false
              [[:a] [:a :b]] false
              ;; equal items that are not the same
              [[[5]] [(map inc [4])]] false
              ;; no vectors
              ['(:a) [:a]] false
              [nil nil] false}}
  [a b]
  (and (vector? a)
       (vector? b)
       (= (count a) (count b))
       (every? true? (map identical? a b))))

(defn- like-entry
  "`v`, which replaces `node`: as a map entry when `node` is one and `v` is a
   pair, so that key and val still take it."
  {:examples {[(first {:a 1}) [:b 2]] [:b 2]
              ;; no pair
              [(first {:a 1}) [3]] [3]
              [(first {:a 1}) nil] nil
              ;; no entry
              [[:a 1] [:b 3]] [:b 3]}}
  [node v]
  (if (and (map-entry? node) (vector? v) (= 2 (count v)))
    (first (array-map (nth v 0) (nth v 1)))
    v))

(defn- replace-element
  "Zipper `zip` with `v` in place of its element, or as it is when `v` is that
   element or a vector of the same items, so that a sequence with nothing
   replaced stays the one it was. Goes by identity: to compare the two could
   realize what is lazy in them."
  {:examples {;; the element itself: the zipper as it is
              [[1 nil] 1] [1 nil]
              [[nil nil] nil] [nil nil]
              [[[:a] nil] [:a]] [[:a] nil]
              ;; another value, also in place of nil
              [[1 nil] 2] [2 {:changed? true}]
              [[nil nil] 0] [0 {:changed? true}]
              [[0 nil] nil] [nil {:changed? true}]
              [[(first {:a 1}) nil] [:a 2]] [[:a 2] {:changed? true}]
              ;; an equal one is not compared
              [[[5] nil] (map inc [4])] [[5] {:changed? true}]}}
  [zip v]
  (let [node (zip/node zip)]
    (if (or (identical? node v) (same-items? node v))
      zip
      (zip/replace zip (like-entry node v)))))

(defn mzone
  "A sub-matcher means a single value matches by the `child` matcher"
  [child]
  (matcher
    :subseq
      (fn [zmr]
        (let [zip (:val zmr)]
          (cond
            (not (zipper? zip))
              (fail
                "expected zipper context (use [pattern*] for sequence matching)"
                :subseq
                zip)
            (zip/end? zip) (fail "unexpected end of sequence" :subseq nil)
            :else (match-element zmr
                                 child
                                 (zip/node zip)
                                 #(zip-advance (replace-element zip %))))))
    ::under [child]))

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

(defn- mzmissing
  "A sub-matcher that matches no element, and runs `child` on nil in its place."
  [child]
  (matcher :subseq
           (fn [zmr]
             (match-element zmr child nil (constantly (:val zmr))))
           ::under [child]))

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

(defn- zip-root*
  "Get the root of a zipper, handling our custom end-marker.
   For end-markers, retrieves root from metadata."
  [z]
  (if-let [root (::zip-root (meta z))]
    root
    (zip/root z)))

(defn- open-seq?
  "Whether `x` is a seq that does not know its length, such as a lazy one: to
   copy it may realize what nobody asked for."
  {:examples {[(map inc [1])] true
              [(cons 0 (map inc [5]))] true
              [(list 3 4)] false
              [[7]] false
              [{}] false
              [nil] false}}
  [x]
  (and (seq? x) (not (counted? x))))

(defn- into-or-vec
  "`items` added to `coll`, or in a vector when `coll` does not take them, as a
   sorted one that cannot compare them."
  {:examples {[[] [1 nil]] [1 nil]
              [#{} [1 1]] #{1}
              [{} []] {}
              [(sorted-set) ["b" "a"]] #{"a" "b"}
              ;; not comparable with each other
              [(sorted-set) [:none "b"]] [:none "b"]
              [(sorted-map) [[:none 1] ["b" 2]]] [[:none 1] ["b" 2]]}}
  [coll items]
  ;; realized before the try, so that what lazy items throw passes
  (let [v (vec items)]
    (try (into coll v)
         (catch #?(:cljs :default
                   :default Exception)
           _
           v))))

(defn- like
  "`items` in a collection of the kind of `coll`: a map for a record, a vector
   for a map entry or another collection that has no empty one, for a map
   when an item is no entry any more, and for a collection that does not take
   the items, as a sorted one that cannot compare them. For a lazy seq, a seq
   that leaves the rest of the items unrealized."
  [coll items]
  (let [e (if (record? coll) {} (or (empty coll) []))]
    (cond
      ;; a list would realize the rest, which may be endless
      (open-seq? coll) (with-meta (sequence items) (meta coll))
      ;; into would reverse a list
      (list? e) (with-meta (apply list items) (meta coll))
      (and (map? e) (not-every? #(and (vector? %) (= 2 (count %))) items))
        (vec items)
      :else (into-or-vec e items))))

(defn- rebuild
  "The value of a match of `original`, a sequence with the seq `items`, whose
   zipper ended with the root `matched`."
  {:examples {;; no element replaced
              [[] nil nil] []
              [(vmr 1) nil nil] {}
              ;; replaced ones, in the kind of the original
              [[:a 1] nil '(:a 2)] [:a 2]
              [(vmr 1) nil '([:val 2])] {:val 2}
              ;; one element found instead of a sequence
              [[:a 4] nil 4] 4
              [["a"] nil "a"] "a"
              ;; a seqable that is no collection gives a seq
              ["a" nil '("a")] '("a")}}
  [original items matched]
  (cond (or (not (coll? original)) (not (seqable? matched)) (string? matched))
          matched
        ;; no element replaced: a copy would realize a lazy one
        (and (seq? original) (identical? items matched)) original
        :else (like original matched)))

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
                     (let [matched (zip-root* (:val result))]
                       (cond-> (vapply (assoc result :failures nil)
                                       (fn [_]
                                         (rebuild original items matched)))
                         ;; no element replaced
                         (identical? items matched) (note-kept original
                                                               original))))))))
      ::under children)))

(def mterm
  "a matcher tests if it is the end of a seq"
  (matcher :subseq
           (fn [zmr]
             (let [zip (:val zmr)]
               (if (zip/end? zip)
                 zmr
                 (fail "expected end of sequence" :subseq (zip/node zip)))))))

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
   Each position holds, in place of the elements before it, what stands for
   them after the match, see `matched-value`.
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
               (conj positions
                     (zip-advance
                       (replace-element z (matched-value result (zip/node z)))))
               (cond-> opaques
                 (:opaque result) (assoc (count items)
                                    (:opaque (nest-opaque result
                                                          (index-of z))))))))))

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
   A success has the zipper the rest ended with, so its sequence holds every
   element replaced in the items and in the rest.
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
                            (vapply (take-length zmr found len attempt sym)
                                    (constantly (:val attempt))))
                   opaque-fail (or opaque-fail
                                   (when (= :opaque (:matcher-type result))
                                     result))]
               (if (settles? attempt result opaque-fail)
                 result
                 (try-lengths zmr found more nxt-matcher sym opaque-fail)))))
     (or opaque-fail (fail "no length worked" :subseq items)))))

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

(defn- kept-after
  "What stands for the value a chain started with after one more step, which
   gave `result` for the value `v`: `kept`, what stood for it before, when the
   step only read `v`."
  {:examples {["a" 1 (vmr 1)] "a"
              ["a" 1 (vmr 2)] 2
              ;; read, in another kind
              ["a" "b" (note-kept (vmr 3) "b" "b")] "a"
              ["a" "b" (note-kept (vmr 4) "b" "c")] "c"}}
  [kept v result]
  (let [v' (matched-value result v)] (if (identical? v' v) kept v')))

(defn mchain
  "Chain multiple matchers sequentially - output of one feeds into next"
  [children]
  (matcher
    :chain (fn [mr]
             (let [original (:val mr)
                   [result kept]
                     (reduce (fn [[mr' kept] child]
                               (let [result (child mr')]
                                 (if (failure? result)
                                   (reduced [result])
                                   [result
                                    (kept-after kept (:val mr') result)])))
                       [mr original]
                       children)]
               (if (failure? result) result (note-kept result original kept))))
    ::under children))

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
  {:examples {;; in any order
              ['[:greedy :as x :min 1 :max 2]]
                (partial = '{:min 1 :max 2 :as x :greedy true})}}
  [args]
  (let [{:keys [min max as] :as opts}
          (loop [[k & more :as args] args
                 opts {}]
            (cond (empty? args) (merge {:min 0} opts)
                  (contains? opts k)
                    (throw (ex-info (str ":repeat option " k " is there twice")
                                    {:option k}))
                  (= :greedy k) (recur more (assoc opts :greedy true))
                  (and (#{:min :max :as} k) (seq more))
                    (recur (rest more) (assoc opts k (first more)))
                  :else (throw (ex-info (str "Unknown :repeat option "
                                             (pr-str k)
                                             ", or one with no value")
                                        {:option k}))))]
    (when-not (and (nat-int? min)
                   (or (nil? max) (and (nat-int? max) (<= min max))))
      (throw (ex-info (str ":repeat needs counts with :min <= :max, got "
                             (pr-str min)
                           " and " (pr-str max))
                      opts)))
    (when-not (or (nil? as) (symbol? as))
      (throw (ex-info (str ":as takes a symbol, got " (pr-str as)) opts)))
    opts))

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

(defn- get-spec
  "Get spec for matcher type, throws if unknown"
  {:examples {[:nope] (comp #{:nope} :type ex-data)}}
  [t]
  (or (get @matcher-specs* t)
      (let [valid-types (keys @matcher-specs*)]
        (throw (ex-info (str "Unknown matcher type: " t
                             "\nValid types: " (sort valid-types))
                        {:type t :valid-types valid-types})))))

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

(defn- wrap-map-value
  "Wrap a pattern value for use in (? :map ...).
   - Core patterns pass through
   - Other values get wrapped in (? :val ...)"
  [v]
  (if (core-pattern? v)
    v
    (list '? :val v)))

(defn map-rewrite
  "Rewrite map literal {} to (? :map ...) core pattern.
   Wraps non-pattern values in (? :val ...).
   Returns nil if not applicable."
  {:examples {[{:a '(? :any)}] (partial = '(? :map :a (? :any)))}}
  [x]
  (when (and (map? x) (not (record? x)))
    (apply list '? :map (mapcat (fn [[k v]] [k (wrap-map-value v)]) x))))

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

(defn vector-rewrite
  "Rewrite vector [] to (? :seq ...) core pattern.
   Automatically wraps non-subseq elements in (? :one ...).
   Appends (? :term) to ensure entire sequence is consumed.
   Returns nil if not applicable."
  {:examples {[[3]] (partial = '(? :seq (? :one (? :val 3)) (? :term)))
              ;; nil for a map entry
              [(first {:a 1})] nil}}
  [x]
  (when (and (vector? x) (not (map-entry? x)))
    (apply list '? :seq (concat (map wrap-seq-element x) ['(? :term)]))))

(defn list-rewrite
  "Rewrite list () to (? :seq ...) core pattern.
   Same as vector-rewrite but for lists.
   Returns nil if not applicable or if it's a core pattern. Throws on a list
   that starts with ? and is no core pattern, such as (? or 1 2).
   Note: fn forms are already skipped by rewrite-pattern, so no check needed here."
  {:examples
     {['(1 2)]
        (partial = '(? :seq (? :one (? :val 1)) (? :one (? :val 2)) (? :term)))
      ['(? :any)] nil}}
  [x]
  (when (and (seq? x) (not (core-pattern? x)))
    (when (= '? (first x))
      (throw (ex-info
               "A core form starts with ? and a keyword, as in (? :or 1 2)"
               {:form x})))
    (apply list '? :seq (concat (map wrap-seq-element x) ['(? :term)]))))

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
  {:examples
     {['(? :seq (? :any) 1 (? :term))]
        (partial = '(? :seq (? :one (? :any)) (? :one (? :val 1)) (? :term)))}}
  [x]
  (when (core-pattern? x)
    (let [[_ t & args] x
          [a & more] args
          named? (symbol? (bound-symbol a))
          new-args (case t
                     :seq (map wrap-seq-element args)
                     (:or :not) (map wrap-literal args)
                     :var (cons (bound-symbol a) (map wrap-literal more))
                     :case (concat (when named? [(bound-symbol a)])
                                   (mapcat (fn [[k & m]]
                                             (cons k (map wrap-literal m)))
                                     (partition-all 2 (if named? more args))))
                     args)]
      (when (and (#{:var :case} t) (core-pattern? a) (not named?))
        (throw (ex-info (str t " needs a name, such as ?x") {:form x})))
      (when (not= args new-args) (list* '? t new-args)))))

(defn set-rewrite
  "Throws an error for set patterns - sets are not supported as patterns."
  {:examples {[[1]] nil}}
  [x]
  (when (set? x)
    (throw
      (ex-info
        "Sets are not supported as patterns. Use (? :or ...) for alternatives or (? :pred #(contains? #{...} %)) for set membership."
        {:set x}))))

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
  {:examples {;; nil without ?
              ['x] nil}}
  [x]
  (when (symbol? x)
    (let [nm (name x)]
      (when (= \? (first nm))
        (if-let [{:keys [sym quantifier greedy?]} (parse-matching-var x)]
          ;; Quantified var: ?x?, ?x+, ?x*, etc.
          (let [var-sym (when sym (symbol (subs (name sym) 1)))
                inner '(? :any)]
            (case quantifier
              :optional (if var-sym
                          (list '? :optional (list '? :var var-sym inner))
                          (list '? :optional inner))
              (:one-or-more :zero-or-more)
                (repeat-pattern inner
                                (if (= quantifier :one-or-more) 1 0)
                                nil
                                var-sym
                                greedy?)))
          ;; Simple var: ?x or ?_ (must not contain forbidden chars)
          (let [var-name (subs nm 1)]
            (when (or (= "" var-name) (re-find forbidden-var-chars var-name))
              (throw (ex-info (str x " is not a variable") {:symbol x})))
            (if (= "_" var-name)
              '(? :any)
              (list '? :var (symbol var-name) '(? :any)))))))))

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

(declare default-rewrite-rules)

(defn- apply-chain-options
  "`base` followed by the pattern of each option, in order."
  {:examples {['(? :any) [[:when 'odd?]]]
                (partial = '(? :-> (? :any) (? :pred odd?)))
              ['(? :any) nil] (partial = '(? :any))}}
  [base opt-pairs]
  (if (seq opt-pairs)
    (apply list
      '?
      :->
      base
      (map (fn [[k v]]
             (rewrite-pattern ((get @var-option-handlers k) v)
                              default-rewrite-rules))
        opt-pairs))
    base))

(defn- structural-option? [k]
  (contains? @structural-option-handlers* k))

(defn- chain-option? [k]
  (contains? @var-option-handlers k))

(defn- var-option-pairs
  "The [option value] pairs of `opts`. Throws on an option neither
   registry knows, or on one with no value."
  {:examples {[[:when 'odd? :take 2]] (partial = '[[:when odd?] [:take 2]])}}
  [opts]
  (let [pairs (partition-all 2 opts)]
    (doseq [[k :as pair] pairs]
      (cond (not (or (structural-option? k) (chain-option? k)))
              (throw (ex-info (str "Unknown variable option " (pr-str k))
                              {:option k}))
            (= 1 (count pair))
              (throw (ex-info (str "Variable option " k " has no value")
                              {:option k}))))
    pairs))

(defn- parse-var-context
  "What `fst`, a variable or the pattern it was rewritten to, matches:
   {:var-sym symbol, :inner pattern}, with :optional? for ?x?, or :min-len,
   :max-len and :greedy? for ?x* and ?x+. nil for anything else."
  {:examples {;; the pattern a rule rewrote it to
              ['(? :var x (? :val 1))]
                (partial = '{:var-sym x :inner (? :val 1)})}}
  [fst]
  (let [ptn (or (when (not= '? fst) (matching-var-rewrite fst)) fst)]
    (when (core-pattern? ptn)
      (let [[_ t arg & more] ptn]
        (case t
          :any {:inner ptn}
          :var {:var-sym arg :inner (first more)}
          :optional (some-> (parse-var-context arg)
                            (assoc :optional? true))
          :repeat (let [{:keys [min max as greedy]} (repeat-options more)]
                    {:var-sym as
                     :inner arg
                     :min-len min
                     :max-len max
                     :greedy? greedy})
          nil)))))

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
  {:examples {;; a var with chain options
              ['(?a :when odd?)]
                (partial = '(? :var a (? :-> (? :any) (? :pred odd?))))
              ;; no var to bind
              ['(?_ :skip 2)] (partial = '(? :repeat (? :any) :min 2 :max 2))}}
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
     :source  - (fn [source schema]) -> what stands in the result for a data
                source, an object that lists its items and is no Clojure
                collection, under the :schema. Without it the object itself
                stays there untrimmed, for a caller that realizes it and then
                calls `restrict-vars`.
                With it, a map pattern can look up items, by position or by a
                map of fields they declare, in a source for which the :schema
                declares a list. Without it, such a pattern is refused.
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
  ([ptn {:keys [rules only schema source resolve eval-fn opaque max-steps]}]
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
                                                (or opaque (constantly false))
                                                false
                                                ;; items of a list are looked up
                                                ;; only in views
                                                (some? source))]
             (binding [*resolve-sym* (or resolve *resolve-sym*)
                       *eval-form* (or eval-fn *eval-form*)
                       *opaque* (or opaque *opaque*)]
               (let [m (core->matcher checked)]
                 (when-not (value-matcher? m)
                   (throw (ex-info (str "Not a pattern: " (pr-str ptn))
                                   {:pattern ptn})))
                 (cond-> m
                   schema (schema/wrap-with-schema-filter schema
                                                          failure?
                                                          {:source source})
                   max-steps (limit-steps max-steps)))))))
       (catch #?(:cljs ExceptionInfo
                 :default clojure.lang.ExceptionInfo)
         e
         (let [f (fail (ex-message e)
                       (if (::schema/undeclared (ex-data e)) :schema :pattern)
                       nil)]
           (with-meta (constantly f) {::compile-failure f})))))))

(defn compile-failure
  "The failure of `m` when compile-pattern could not compile its pattern,
   else nil."
  [m]
  (::compile-failure (meta m)))

(defn restrict-vars
  "Trim each variable in `vars` to the schema that `result`, the match that
   bound it, recorded for it. A compiled matcher trims plain data already;
   call this once the collections a variable holds are realized."
  [vars result]
  (schema/filter-vars-by-schema vars (::schema/var-schemas (meta result))))

;;-----------------------------------------------------------------------------
;; Rule: Pattern → Template Transformation
;;-----------------------------------------------------------------------------
(defn substitute-template
  "Replace ?vars in template with bound values from vars map.
   Handles quantifier suffixes (?x*, ?x+, ?x?) by stripping them.
   Variables not found in vars are left unchanged."
  {:examples {;; strips a quantifier, leaves an unbound var
              ['[?x ?rest* ?z] {'x 1 'rest [2]}] (partial = '[1 [2] ?z])}}
  [template vars]
  (walk/postwalk
    (fn [x]
      (if (variable? x)
        (let [nm (name x)
              ;; Strip ? prefix and any quantifier suffix
              base (if-let [[_ b] (re-matches #"\?([^\s\?\+\*\!]+)[\?\+\*]?\!?"
                                              nm)]
                     b
                     (subs nm 1))
              var-sym (symbol base)]
          (get vars var-sym x))
        x))
    template))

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

(defn apply-rules
  "Apply rules recursively throughout a data structure (bottom-up).
   Each node is replaced by what the first matching rule returns. A rule
   matches when it returns anything other than nil, false included; only nil
   means no match.
   Returns the fully transformed structure."
  [rules data]
  (walk/postwalk #(rewrite-node rules %) data))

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
     `(let [matcher# (compile-pattern '~pattern
                                      (assoc ~opts :source schema/seal-source))]
        (fn [data#]
          (let [result# (matcher# (vmr data#))]
            (if (failure? result#)
              result#
              (let [~'$ (:val result#)
                    ~vars-sym (:vars result#)
                    ~@bindings]
                ~body))))))))
