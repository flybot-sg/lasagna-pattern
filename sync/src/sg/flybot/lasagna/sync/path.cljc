(ns sg.flybot.lasagna.sync.path
  "Paths into a data tree, and what a pattern reads by them.

   A path is a sequence of segments, written like a pattern's keys: a plain
   key, a query that looks up an entity, e.g. `{:post/id 1}`, or, in a change
   path, `?_` for any one segment.

   Answers which paths a pattern reads (`reads`), whether paths can address
   the same data (`overlap?`, `affected?`), whether a read covers a change
   (`covers?`), and gets, puts and removes what is at a path of a tree
   (`get-path`, `assoc-path`, `remove-path`).

   Pure, and knows nothing of subscriptions, replicas or messages: a tree is
   anything that maps, `ILookup`s and sequential collections make up."
  (:require [sg.flybot.lasagna.pattern.impl :as impl]))

;;=============================================================================
;; Read-sets
;;=============================================================================
(defn- rewrite
  "Rewrite `pattern` to core `(? :type ...)` forms, as `compile-pattern`
   does. Purely syntactic: no symbol is resolved."
  [pattern {:keys [rules only]}]
  (cond only (impl/rewrite-pattern pattern only)
        rules (-> pattern
                  (impl/rewrite-pattern rules)
                  (impl/rewrite-pattern impl/default-rewrite-rules))
        :else (impl/rewrite-pattern pattern impl/default-rewrite-rules)))

(defn- map-form-entries
  "Key/matcher pairs of a core `(? :map k m ...)` form, or nil."
  [form]
  (when (and (seq? form) (= '? (first form)) (= :map (second form)))
    (partition 2 (nnext form))))

(defn- form-reads
  [form path]
  (let [entries (map-form-entries form)]
    (if (seq entries)
      (mapcat (fn [[k m]] (form-reads m (conj path k))) entries)
      [path])))

(defn reads
  "The read-set of `pattern`: the set of paths into the data whose subtrees
   the pattern can depend on. Worked out from the pattern alone, without
   running it.

   Nested map patterns, including indexed lookups such as `{{:id 1} ?x}`,
   extend the path. The path stops at the first part that is not a map
   pattern: a variable, a literal, a predicate or a sequence pattern depends
   on the whole subtree there, so a pattern over a sequence depends on all
   of it.

   Takes the `:rules` / `:only` options of `run`. A pattern that does not
   compile throws, as it does in `run`."
  ([pattern] (reads pattern {}))
  ([pattern opts] (set (form-reads (rewrite pattern opts) []))))

(defn ^:no-doc segments-overlap?
  "Can path segments `a` and `b` address the same data?

   - `?_` (in a change path) matches any segment.
   - Two map segments are lookup queries. They are disjoint only when they
     disagree on a shared key, e.g. `{:id 1}` and `{:id 2}`; `{:id 1}` and
     `{:author \"bob\"}` may select the same entity.
   - A map against a non-map segment may overlap.
   - Anything else overlaps only when equal."
  [a b]
  (cond (or (= '?_ a) (= '?_ b)) true
        (= a b) true
        (and (map? a) (map? b))
          (not-any? (fn [[k v]] (and (contains? b k) (not= v (get b k)))) a)
        (or (map? a) (map? b)) true
        :else false))

(defn overlap?
  "Can paths `p` and `q` address overlapping data? True when one is a prefix
   of the other, segment by segment, under the rules of `affected?`."
  [p q]
  (every? true? (map segments-overlap? p q)))

(defn ^:no-doc query-match
  [coll q]
  (some #(when (and (map? %) (every? (fn [[k v]] (= v (get % k))) q)) %) coll))

(defn get-path
  "The value at `path` in `tree`, through maps and any `ILookup`, or
   `not-found`. A query segment, e.g. `{:post/id 1}`, also finds the first
   matching entity of a plain sequential collection, by scanning it. An
   entity collection of a replica looks it up itself: it knows an entity by
   its id even when it holds only some of its fields, without the id."
  [tree path not-found]
  (loop [node tree
         [k & ks :as path] (seq path)]
    (cond (empty? path) node
          (and (map? k)
               (sequential? node)
               (or (vector? node) (not (associative? node))))
            (if-let [v (query-match node k)]
              (recur v ks)
              not-found)
          (not (or (map? node)
                   #?(:clj (instance? clojure.lang.ILookup node)
                      :cljs (satisfies? ILookup node))))
            not-found
          :else (let [v (get node k :sg.flybot.lasagna.sync/absent)]
                  (if (= :sg.flybot.lasagna.sync/absent v)
                    not-found
                    (recur v ks))))))

(defn- var-symbol? [x] (and (symbol? x) (= \? (first (name x)))))

(defn ^:no-doc covers?
  "Does read path `read` cover change path `path`: is `path` at or below it,
   segment by segment? A query segment of the read covers an entity that
   matches it before the change, or, for an entity the change creates,
   after it; so a change cannot move an entity into the read-set. For query
   reads the subscriber's tree, checked by `write-allowed?`, is the real
   boundary."
  [read path before after]
  (and (<= (count read) (count path))
       (every? true?
               (map-indexed
                 (fn [i r]
                   (let [s (nth path i)]
                     (cond (var-symbol? r) true
                           (= r s) true
                           (and (map? r) (map? s))
                             (let [prefix (subvec (vec path) 0 (inc i))
                                   match? (fn [data]
                                            (let [e (get-path data prefix nil)]
                                              (and (map? e)
                                                   (every? (fn [[k v]]
                                                             (or (var-symbol? v)
                                                                 (= v
                                                                    (get e k))))
                                                           r))))]
                               (if (= :sg.flybot.lasagna.sync/absent
                                      (get-path before
                                                prefix
                                                :sg.flybot.lasagna.sync/absent))
                                 (match? after)
                                 (match? before)))
                           :else false)))
                 read))))

(defn ^:no-doc with-query-fields
  "The read path `path`, and the fields that its queries look at where it goes
   on below them: `[:posts {:slug \"x\"} :title]` also depends on
   `[:posts {:slug \"x\"} :slug]`."
  [path]
  (let [path (vec path)]
    (into [path]
          (mapcat (fn [i]
                    (let [q (nth path i)]
                      (when (map? q)
                        (map #(conj (subvec path 0 (inc i)) %) (keys q))))))
          (range (dec (count path))))))

(defn affected?
  "Can a change at any of `changes` affect a pattern with read-set `rs`?

   `changes` is a collection of paths into the data, written like the
   pattern's keys, e.g. `[[:posts {:post/id 1}]]`. A change at a path
   covers everything under it, and `?_` matches any one segment, e.g.
   `[?_ :posts {:post/id 1}]` for a collection that appears under every role.
   A change of a field that a query of the pattern looks at affects it too:
   the query may then find another entity, or none.

   nil `changes` means unknown, so every pattern is affected."
  [rs changes]
  (if (nil? changes)
    true
    (boolean (some (fn [r] (some #(overlap? r %) changes))
                   (mapcat with-query-fields rs)))))

^:rct/test
(comment
  (reads '{:posts ?all}) ;=> #{[:posts]}
  (reads '{:member {:posts {{:post/id 1} ?post}} :me {:name ?n}})
  ;=> #{[:member :posts {:post/id 1}] [:me :name]}
  ;; sequence patterns depend on the whole sequence
  (reads '{:posts [{:title ?t} ?_*]}) ;=> #{[:posts]}
  ;; literals, predicates and wildcards are reads too
  (reads '{:a 1 :b (?b :when even?) :c ?_}) ;=> #{[:a] [:b] [:c]}
  ;; a pattern that is not a map reads everything
  (reads '[?x ?y]) ;=> #{[]}
  (def rs (reads '{:posts {{:post/id 1} ?post}}))
  (affected? rs [[:posts {:post/id 1}]]) ;=> true
  (affected? rs [[:posts {:post/id 1} :title]]) ;=> true
  (affected? rs [[:posts {:post/id 2}]]) ;=> false
  (affected? rs [[:users {:user/id 1}]]) ;=> false
  ;; a change above the read covers it: the collection as a whole changed
  (affected? rs [[:posts]]) ;=> true
  ;; queries on different keys may select the same entity
  (affected? rs [[:posts {:post/author "bob"}]]) ;=> true
  ;; reading a whole collection is affected by any entity in it
  (affected? (reads '{:posts ?all}) [[:posts {:post/id 9}]]) ;=> true
  ;; ?_ matches any segment, e.g. any role
  (affected? (reads '{:member {:posts ?all}}) [['?_ :posts {:post/id 1}]]) ;=> true
  (affected? (reads '{:member {:users ?all}}) [['?_ :posts {:post/id 1}]]) ;=> false
  (affected? rs nil) ;=> true
  (affected? rs []) ;=> false
  (get-path {:a {:b 1}} [:a :b] :none) ;=> 1
  (get-path {:a {:b 1}} [:a :c] :none) ;=> :none
  (get-path {:a nil} [:a] :none) ;=> nil
  (get-path {:a 1} [:a :b] :none) ;=> :none
)

(defn ^:no-doc assoc-path
  "Put `v` at `path`, through maps and other associative non-vectors (e.g.
   a replica's entity collections); anything else on the way becomes a map."
  [m [k & ks :as path] v]
  (if (empty? path)
    v
    (let [m (if (or (map? m) (and (associative? m) (not (vector? m)))) m {})]
      (assoc m k (assoc-path (get m k) ks v)))))

(defn ^:no-doc remove-path
  "Remove what is at `path`: `dissoc` from a map, `(assoc coll k nil)` from
   another associative (an entity collection's removal)."
  [m path]
  (if (empty? path)
    {}
    (let [parent-path (pop (vec path))
          k (peek (vec path))
          parent (get-path m parent-path :sg.flybot.lasagna.sync/absent)]
      (cond (map? parent) (assoc-path m parent-path (dissoc parent k))
            (and (associative? parent) (not (vector? parent)))
              (assoc-path m parent-path (assoc parent k nil))
            :else m))))

(defn ^:no-doc below?
  "Is `path` below one of the set `paths`, other than itself?"
  [paths path]
  (boolean (some #(contains? paths (subvec (vec path) 0 %))
                 (range (count path)))))

(defn ^:no-doc query-matches
  "The entities at `prefix` in `tree` that match query `q`: all of them in a
   plain sequential collection, as a subscriber's tree may hide the first;
   otherwise the one a lookup gives."
  [tree prefix q]
  (let [node (get-path tree prefix nil)]
    (if (and (sequential? node) (or (vector? node) (not (associative? node))))
      (filterv #(query-match [%] q) node)
      (if-some [entity (get-path tree (conj prefix q) nil)]
        [entity]
        []))))

(defn ^:no-doc whole-around
  "The path of the value that `data` holds whole around `path`, e.g. a list
   with no declared identity around one of its items; `path` itself when there
   is none."
  [data path]
  (let [path (vec path)]
    (or (first
          (filter (fn [p]
                    (let [v (get-path data p :sg.flybot.lasagna.sync/absent)]
                      (not (or (= :sg.flybot.lasagna.sync/absent v)
                               (map? v)
                               (and (associative? v) (not (vector? v)))))))
            (map #(subvec path 0 %) (range 1 (count path)))))
        path)))
