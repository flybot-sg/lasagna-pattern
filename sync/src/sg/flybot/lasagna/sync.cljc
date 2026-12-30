(ns sg.flybot.lasagna.sync
  "Keep the result of a pattern up to date somewhere else as the underlying
   data changes.

   Built on `sg.flybot.lasagna.pattern` and following its design: data in, data out,
   no I/O. Sync never changes the user's source data; the user owns mutations
   and storage and tells sync when something changed.

   ## Pieces

   - `run`                      — run a pattern, result as plain data
   - `ViewDelta`                — diff/patch/combine results; `replace-delta`
                                  is the default, editscript is in
                                  `sg.flybot.lasagna.sync.editscript`
   - `reads` / `affected?`      — what a pattern depends on, and whether a
                                  change can affect it
   - `registry` and friends     — server side of `:view` subscriptions; pure,
                                  every call returns `[registry messages]`;
                                  `handle` applies a client message
   - `Replica`                  — mergeable entity state; LWW default in
                                  `sg.flybot.lasagna.sync.lww`
   - `client` / `receive`       — client side of `:view` subscriptions; pure.
                                  `sg.flybot.lasagna.sync.connection` wraps it
                                  in an async, callback API

   ## Example

   ```clojure
   (def db (atom {:posts [{:id 1 :title \"Hello\"}]}))

   ;; server
   (let [[reg msgs] (subscribe (registry) :s1 {:pattern '{:posts ?posts}
                                               :data    #(deref db)})]
     ;; send msgs to the client, keep reg
     )

   ;; the user changes the data, then tells sync
   (swap! db update :posts conj {:id 2 :title \"World\"})
   (notify reg)   ;=> [reg' [{:type :push :sub :s1 :base 1 :version 2 :delta ...}]]

   ;; client
   (reduce receive (client) msgs)
   ```

   Messages are data, and sending them is the caller's job."
  (:require [sg.flybot.lasagna.pattern.impl :as impl]
            [sg.flybot.lasagna.sync.edn :as sync-edn]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]))

;;=============================================================================
;; Read-sets
;;=============================================================================

(defn- rewrite
  "Rewrite `pattern` to core `(? :type ...)` forms, as `compile-pattern`
   does. Purely syntactic: no symbol is resolved."
  [pattern {:keys [rules only]}]
  (cond
    only  (impl/rewrite-pattern pattern only)
    rules (-> pattern
              (impl/rewrite-pattern rules)
              (impl/rewrite-pattern impl/default-rewrite-rules))
    :else (impl/rewrite-pattern pattern impl/default-rewrite-rules)))

(defn- map-form-entries
  "Key/matcher pairs of a core `(? :map k m ...)` form, or nil."
  [form]
  (when (and (seq? form) (= '? (first form)) (= :map (second form)))
    (partition 2 (nnext form))))

(defn- form-reads [form path]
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
  ([pattern]
   (reads pattern {}))
  ([pattern opts]
   (set (form-reads (rewrite pattern opts) []))))

(defn- segments-overlap?
  "Can path segments `a` and `b` address the same data?

   - `?_` (in a change path) matches any segment.
   - Two map segments are lookup queries. They are disjoint only when they
     disagree on a shared key, e.g. `{:id 1}` and `{:id 2}`; `{:id 1}` and
     `{:author \"bob\"}` may select the same entity.
   - A map against a non-map segment may overlap.
   - Anything else overlaps only when equal."
  [a b]
  (cond
    (or (= '?_ a) (= '?_ b)) true
    (= a b)                  true
    (and (map? a) (map? b))  (not-any? (fn [[k v]] (and (contains? b k) (not= v (get b k)))) a)
    (or (map? a) (map? b))   true
    :else                    false))

(defn overlap?
  "Can paths `p` and `q` address overlapping data? True when one is a prefix
   of the other, segment by segment, under the rules of `affected?`."
  [p q]
  (every? true? (map segments-overlap? p q)))

(defn- query-match [coll q]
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
          :else (let [v (get node k ::absent)]
                  (if (= ::absent v) not-found (recur v ks))))))

(defn- byte-array?
  "A `byte[]` on the JVM; an `Int8Array`, `Uint8Array` or
   `Uint8ClampedArray` in JavaScript. Other typed arrays are not."
  [x]
  #?(:clj  (bytes? x)
     :cljs (or (instance? js/Uint8Array x) (instance? js/Int8Array x)
               (instance? js/Uint8ClampedArray x))))

#?(:cljs
   (defn- unsigned-bytes [x] (js/Uint8Array. (.-buffer x) (.-byteOffset x) (.-byteLength x))))

(defn- same-bytes? [a b]
  #?(:clj  (java.util.Arrays/equals ^bytes a ^bytes b)
     :cljs (let [a (unsigned-bytes a) b (unsigned-bytes b)]
             (and (= (.-length a) (.-length b))
                  (loop [i 0]
                    (or (= i (.-length a))
                        (and (== (aget a i) (aget b i)) (recur (inc i)))))))))

(declare same-walk?)

(defn shown-by
  "A `shown` fn for `restrict`: the value `tree` shows at a path, as plain
   data, with `realize` applied (default `identity`)."
  ([tree] (shown-by tree identity))
  ([tree realize]
   (fn [path not-found]
     (let [v (get-path tree path ::absent)]
       (if (= ::absent v) not-found (evaluation/plain realize v))))))

(defn- var-symbol? [x]
  (and (symbol? x) (= \? (first (name x)))))

(defn- covers?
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
                    (cond
                      (var-symbol? r) true
                      (= r s)         true
                      (and (map? r) (map? s))
                      (let [prefix (subvec (vec path) 0 (inc i))
                            match? (fn [data]
                                     (let [e (get-path data prefix nil)]
                                       (and (map? e)
                                            (every? (fn [[k v]] (or (var-symbol? v) (= v (get e k)))) r))))]
                        (if (= ::absent (get-path before prefix ::absent))
                          (match? after)
                          (match? before)))
                      :else false)))
                read))))

(def ^:private write-checks
  "How many times `write-allowed?` checks a path whose source keeps moving
   under it."
  5)

(defn- with-query-fields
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

;;=============================================================================
;; View deltas
;;=============================================================================

(defprotocol ViewDelta
  "Turns one pattern result into another. Deltas must be plain data so they
   can be sent over the wire."
  (-diff [d old new]
    "Return a delta that turns `old` into `new`.")
  (-patch [d old delta]
    "Apply `delta` to `old`, the exact value it was computed from.")
  (-combine [d delta1 delta2]
    "Return one delta equivalent to applying `delta1` then `delta2`."))

(def replace-delta
  "Default `ViewDelta`: a delta is `{:replace new-value}`. No dependencies,
   always correct, and larger than an edit script for small changes."
  (reify ViewDelta
    (-diff [_ _ new] {:replace new})
    (-patch [_ _ delta] (:replace delta))
    (-combine [_ _ delta2] delta2)))

(defn patch
  "Apply `delta` to `old` with `ViewDelta` `d`. A nil delta changes nothing."
  [d old delta]
  (if (nil? delta)
    old
    (-patch d old delta)))

(defn combine
  "One delta equivalent to applying `delta1` then `delta2`. Nil deltas are
   skipped."
  [d delta1 delta2]
  (cond
    (nil? delta1) delta2
    (nil? delta2) delta1
    :else (-combine d delta1 delta2)))

^:rct/test
(comment
  (diff replace-delta {:a 1} {:a 1}) ;=> nil
  (diff replace-delta {:a 1} {:a 2}) ;=> {:replace {:a 2}}
  (patch replace-delta {:a 1} {:replace {:a 2}}) ;=> {:a 2}
  (patch replace-delta {:a 1} nil) ;=> {:a 1}
  (combine replace-delta {:replace 1} {:replace 2}) ;=> {:replace 2}
  (combine replace-delta nil {:replace 2}) ;=> {:replace 2}
  )

;;=============================================================================
;; Replicas
;;=============================================================================

(defprotocol Replica
  "Entity state that merges. The entity model, the merge rules and the
   shape of state and deltas belong to the implementation; sync only moves
   deltas around. State and deltas must be plain data. The default is
   `sg.flybot.lasagna.sync.lww/replica`."
  (empty-state [r]
    "Initial state.")
  (merge-delta [r state delta]
    "State after merging `delta`. Must be idempotent, commutative and
     associative, so duplicates and reordering are harmless.")
  (local-delta [r state after] [r state after paths]
    "Delta for a local edit: the user turned `(as-data r state)` into
     `after`, however they liked. With `paths`, `after` is known to differ
     only at those paths, so only they need comparing; an implementation
     may ignore the hint and compare everything.")
  (as-data [r state]
    "Data that patterns run against. Plain data, or a map whose parts are
     computed when read.")
  (delta-paths [r delta]
    "Paths in `as-data` that `delta` touches. Empty for a delta that
     changes nothing.")
  (slice [r state paths]
    "A delta holding the part of `state` that overlaps `paths` (see
     `overlap?`), e.g. a subscriber's read-set.")
  (restrict [r delta shown seen]
    "What of `delta` one subscriber may receive. `shown` is a fn of
     `[path not-found]` giving the plain value the subscriber's own tree
     shows there (see `shown-by`); whatever the tree hides never reaches
     the subscriber. `seen` is what this implementation returned for the
     same subscriber last time (nil at first), e.g. the entities it was
     sent, so that it can hold back removals of what the subscriber never
     received. Returns `[delta seen]`.")
  (validate [r delta]
    "Check a delta a client sent: its shape, and that it only addresses
     what a client may change. Returns `{:error {:type :message}}`, or
     `{:actor a}` with the actor it comes from."))

;;=============================================================================
;; History and storage
;;=============================================================================

(defprotocol History
  "Recent pushes of one subscription, so that a client reconnecting with
   the version it holds can catch up without a snapshot. Values are
   immutable: `record` returns a new history."
  (record [h push]
    "History after recording `push`, a `:push` message with `:base` and
     `:version`.")
  (since [h version]
    "The pushes after `version`, oldest first, forming an unbroken chain;
     nil when the history does not reach back that far."))

(defrecord MemoryHistory [limit pushes]
  History
  (record [h push]
    (let [pushes (conj pushes push)]
      (assoc h :pushes (if (> (count pushes) limit)
                         (subvec pushes (- (count pushes) limit))
                         pushes))))
  (since [_ version]
    (let [tail (vec (drop-while #(not= version (:base %)) pushes))]
      (when (and (seq tail)
                 (every? true? (map #(= (:version %1) (:base %2)) tail (rest tail))))
        tail))))

(defn memory-history
  "An in-memory `History` keeping the last `:limit` pushes (default 100)."
  ([]
   (memory-history {}))
  ([{:keys [limit] :or {limit 100}}]
   (->MemoryHistory limit [])))

^:rct/test
(comment
  (def h (reduce record (memory-history {:limit 3})
                 (for [v (range 1 6)] {:type :push :base v :version (inc v)})))
  (map :version (since h 3)) ;=> [4 5 6]
  (map :version (since h 5)) ;=> [6]
  ;; too old: trimmed away
  (since h 1) ;=> nil
  ;; a gap (a snapshot in between) breaks the chain
  (since (record h {:type :push :base 9 :version 10}) 4) ;=> nil
  )

(defprotocol Store
  "Async key-value storage for a client's subscriptions, so they survive a
   restart. Every operation calls `cb` once with `{:result ...}` or
   `{:error ...}`. Values are plain data. Implementations are in
   `sg.flybot.lasagna.sync.store`."
  (load-item [s k cb]
    "`{:result value}`, or `{:result nil}` when there is none.")
  (save-item [s k v cb]
    "Store `v` under `k`; `{:result k}`.")
  (remove-item [s k cb]
    "Remove `k`; `{:result k}`.")
  (item-keys [s cb]
    "`{:result #{keys}}`."))

;;=============================================================================
;; Server: subscription registry
;;=============================================================================
(defn registry
  "An empty subscription registry. A plain value; every operation returns
   `[registry messages]` and sending the messages is the caller's job.

   Options (apply to every subscription):
   - `:delta`   — `ViewDelta` implementation (default `replace-delta`)
   - `:history` — an empty `History`, e.g. `(memory-history)`, copied for
                  each subscription; lets a reconnecting client catch up
                  (default none: reconnecting means a snapshot)
   - the options of `run`. A `:schema` trims what a `:view` subscription is
     sent. A `:replica` one is sent what its own tree shows, so leave hidden
     fields out of that tree.

   For `:replica` subscriptions:
   - `:replica` — the server's `Replica`, e.g. `(lww/replica {:actor
                  \"server\" :collections ...})`. It holds the canonical
                  state that every subscriber's replica merges with.
   - `:source`  — the canonical data tree that scopes are relative to,
                  without role restrictions (or a no-arg fn returning it),
                  e.g. `{:posts posts}` for role trees `{:member {:posts
                  member-posts}}`. Sync reads it to learn about changes;
                  it never writes to it. A path it cannot be read at, e.g.
                  because its database failed, is left as it is in the
                  canonical state and read again at the next `notify`,
                  `commit`, subscribe or resync, or `(notify reg {:changes
                  []})` (see `unread?`). Until then the subscriptions
                  reading there get `:unavailable` instead of snapshots,
                  and their changes are answered `:unavailable`; others
                  go on. A path no subscription reads any more is dropped.
                  Sync cannot tell a failure that passes from one that
                  does not: a path that always fails keeps its readers
                  unavailable, and is reported each time it is read
                  (`:on-unavailable`) (see #52).
   - `:check`   — optional fn of an incoming delta, returning nil or an
                  error `{:type :message}`, e.g. a clock-drift check
   - `:handlers` — `sync.edn` handlers for values EDN has no syntax for,
                  the same as the transport's; resume digests use them

   - `:on-unavailable` — fn of `[exception context]`, called when a data
                  tree throws while sync reads it, or a pattern while it
                  runs, e.g. to log it: the client is not told what was
                  thrown (default: a warning on stderr). `context` is `{:sub id}`, the subscription being
                  served (its tree, or the source read for it), or
                  `{:source paths}`. May be called more than once for one
                  failure, e.g. when the registry is updated in a `swap!`
                  that retries."
  ([] (registry {}))
  ([opts]
   (let [opts (merge {:delta replace-delta
                      :on-unavailable evaluation/report-unavailable}
                     opts)]
     (cond-> {::opts opts ::subs {}}
       (:replica opts) (assoc ::canonical (empty-state (:replica opts)))))))

(defn subscriptions
  "Ids of the registry's subscriptions."
  [reg]
  (set (keys (::subs reg))))

(defn- snapshot-msg [id {:keys [version result]}]
  {:type :snapshot :sub id :version version :result result})

(defn- error-msg [id err]
  {:type :error :sub id :error err})

(defn- unavailable-msgs
  "What subscription `id` is told when its tree cannot be read: an
   `:unavailable` error, if its client said it sends again what is
   answered so (`:retry true` on subscribe). A client that did not, e.g.
   one built before #51, is told nothing: it would take the error for a
   refusal and drop what it holds. It keeps that, pending changes
   included, and is sent a snapshot at the first `notify` or `commit`
   after the tree builds again (see `catch-up`).

   `:view` subscriptions are sent `:unavailable` either way: an older
   client takes it as the `:exception` it was sent before, and a view
   holds no changes to lose."
  [sub id err]
  (if (:retry? sub) [(error-msg id err)] []))

(defn- replica? [sub]
  (= :replica (:mode sub)))

(defn- scoped
  "A subscriber's tree under its scope."
  [{:keys [data scope]}]
  (evaluation/from-tree #(get-path (evaluation/data-of data) scope nil)))

(defn- assoc-path
  "Put `v` at `path`, through maps and other associative non-vectors (e.g.
   a replica's entity collections); anything else on the way becomes a map."
  [m [k & ks :as path] v]
  (if (empty? path)
    v
    (let [m (if (or (map? m) (and (associative? m) (not (vector? m)))) m {})]
      (assoc m k (assoc-path (get m k) ks v)))))

(defn- remove-path
  "Remove what is at `path`: `dissoc` from a map, `(assoc coll k nil)` from
   another associative (an entity collection's removal)."
  [m path]
  (if (empty? path)
    {}
    (let [parent-path (pop (vec path))
          k           (peek (vec path))
          parent      (get-path m parent-path ::absent)]
      (cond
        (map? parent)
        (assoc-path m parent-path (dissoc parent k))

        (and (associative? parent) (not (vector? parent)))
        (assoc-path m parent-path (assoc parent k nil))

        :else m))))

(defn- below?
  "Is `path` below one of the set `paths`, other than itself?"
  [paths path]
  (boolean (some #(contains? paths (subvec (vec path) 0 %))
                 (range (count path)))))

(defn- entity-key
  "The path segment `replica` stores `entity` under, when it is put at query
   `q` of what is at `prefix`: its id, e.g. `{:post/id 1}`, in a declared
   collection, else `q` itself. Nil when the entity does not say its id."
  [replica prefix q entity]
  (let [none (empty-state replica)]
    (try (some-> (delta-paths replica
                              (local-delta replica
                                           none
                                           (assoc-path (as-data replica none)
                                                       (conj prefix q)
                                                       entity)))
                 first
                 (nth (count prefix)))
         ;; the replica refuses an entity without an id
         (catch #?(:clj Exception
                   :cljs :default)
           _
           nil))))

(defn- entity-query
  "Where in read path `path` an entity is looked up by something else than what
   `replica` stores it under, e.g. 1 for `[:posts {:slug \"x\"}]` where posts
   are stored by id. Nil when nowhere: the path is then the stored one."
  [replica path]
  (let [path (vec path)]
    (first
      (filter
        (fn [i]
          (let [q (nth path i)]
            (and (map? q)
                 (not= q
                       (entity-key replica (subvec path 0 i) q {::any true})))))
        (range (count path))))))

(defn- entity-paths
  "The stored paths that read path `path` comes to when its query at `i` finds
   the entity stored under `k`: also the fields the query looks at, without
   which it could not be found again."
  [path i k]
  (mapv #(assoc % i k) (with-query-fields path)))

(defn- stored-keys
  "What the entities at `prefix` that match query `q` in `state` are stored
   under."
  [replica state prefix q]
  (let [data (as-data replica state)
        n (count prefix)]
    (into #{}
          (comp (filter #(< n (count %)))
                (map #(nth % n))
                (distinct)
                (filter #(query-match [(get-path data (conj prefix %) nil)] q)))
          (delta-paths replica (slice replica state [(conj prefix q)])))))

(defn- query-matches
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

(defn- source-reads
  "What source tree `src` has for read path `path`, as `[stored-path value]`
   pairs, the value `::absent` where it has nothing. `:found` is what the path
   finds there, an entity found by a query under its id. `:left` is what
   became of the entities that the query finds in `state` but no longer in the
   source."
  [replica realize state src path]
  (let [value (fn [tree p]
                (let [v (get-path tree p ::absent)]
                  (if (= ::absent v) v (evaluation/plain realize v))))]
    (if-let [i (entity-query replica path)]
      (let [prefix (subvec (vec path) 0 i)
            q (nth path i)
            found (into {}
                        (map (fn [e] [(or (entity-key replica
                                                      prefix
                                                      q
                                                      (evaluation/plain realize
                                                                        e))
                                          q) e]))
                        (query-matches src prefix q))]
        {:found (vec (for [[k e] found
                           p (entity-paths path i k)]
                       [p (value e (subvec p (inc i)))]))
         :left (vec (for [k (stored-keys replica state prefix q)
                          :when (not (contains? found k))
                          p (entity-paths path i k)]
                      [p (value src p)]))})
      {:found [[path (value src path)]]})))

(defn- whole-around
  "The path of the value that `data` holds whole around `path`, e.g. a list
   with no declared identity around one of its items; `path` itself when there
   is none."
  [data path]
  (let [path (vec path)]
    (or (first (filter (fn [p]
                         (let [v (get-path data p ::absent)]
                           (not (or (= ::absent v)
                                    (map? v)
                                    (and (associative? v) (not (vector? v)))))))
                 (map #(subvec path 0 %) (range 1 (count path)))))
        path)))

(defn- incorporate
  "Bring the canonical state up to date with the source at `paths`, each
   read on its own, entities under their id whatever query finds them (see
   `source-reads`). Where one path finds a value whole and another a part of
   it, it is stored whole; a part found alone takes the place of a whole value
   stored before. Returns `[state delta failed]`: delta nil when nothing
   changed, `failed` the paths the source could not be read at (see
   `from-tree`), left as they are."
  [{:keys [replica source realize] :or {realize identity} :as opts} state paths]
  (let [src (evaluation/attempt opts
                                {:source (set paths)}
                                #(evaluation/from-tree
                                   (fn [] (evaluation/data-of source))))]
    (if (evaluation/unavailable? src)
      [state nil (set paths)]
      (let [found-at (fn [path]
                       (evaluation/from-tree
                         #(source-reads replica realize state src path)))
            [found left failed] (reduce (fn [[found left failed] path]
                                          (let [r (evaluation/attempt
                                                    opts
                                                    {:source #{path}}
                                                    #(found-at path))]
                                            (if (evaluation/unavailable? r)
                                              [found left (conj failed path)]
                                              [(into found (:found r))
                                               (into left (:left r)) failed])))
                                  [[] [] #{}]
                                  paths)
            outer (into #{} (map first) found)
            entries (into left (remove #(below? outer (first %))) found)
            before (as-data replica state)
            after (reduce (fn [data [p v]]
                            (if (= ::absent v)
                              (remove-path data (whole-around data p))
                              (assoc-path data p v)))
                    before
                    entries)
            delta (local-delta replica
                               state
                               after
                               (map #(whole-around before (first %)) entries))]
        (if (empty? (delta-paths replica delta))
          [state nil failed]
          [(merge-delta replica state delta) delta failed])))))

(defn- tree-shown
  "The `shown` fn of `tree`, a subscriber's scoped tree or the source. Its
   reads are the tree's: a failure in them is the tree's (see
   `from-tree`)."
  [opts tree]
  (let [shown (shown-by tree (or (:realize opts) identity))]
    (fn [path not-found] (evaluation/from-tree #(shown path not-found)))))

(defn- shown-for
  "The `shown` fn of a subscription's scoped tree."
  [opts sub]
  (tree-shown opts (scoped sub)))

(defn- joined
  "One delta holding what `deltas`, merged in order, come to."
  [replica deltas]
  (slice replica
         (reduce (partial merge-delta replica) (empty-state replica) deltas)
         [[]]))

(defn- same-elements?
  "Sets `a` and `b`, of the same size: is each element of `a` the same
   value as its own element of `b`? Elements one holds as the other does
   (`contains?`) pair off at once; the rest, usually just byte arrays,
   are matched one by one, greedily, which is enough since sameness is an
   equivalence."
  [a b]
  (let [xs (remove #(contains? b %) a)
        ys (filterv #(not (contains? a %)) b)]
    (and (= (count xs) (count ys))
         (loop [xs (seq xs) ys (transient ys)]
           (if (nil? xs)
             true
             (let [x (first xs)
                   n (count ys)
                   i (loop [i 0]
                       (cond (= i n)                    nil
                             (same-walk? x (nth ys i))  i
                             :else                      (recur (inc i))))]
               ;; a match leaves by the last element taking its place
               (and (some? i)
                    (recur (next xs) (pop! (assoc! ys i (nth ys (dec n))))))))))))

(defn- same-walk?
  "`same-value?` in one walk: `=` only on what holds no collection."
  [a b]
  (cond
    (identical? a b) true
    (byte-array? a)  (and (byte-array? b) (same-bytes? a b))
    (map? a)         (and (map? b) (= (count a) (count b))
                          (or (not (or (record? a) (record? b))) (= (type a) (type b)))
                          (reduce-kv (fn [_ k v]
                                       (let [w (get b k ::absent)]
                                         (if (and (not= ::absent w) (same-walk? v w)) true (reduced false))))
                                     true a))
    (set? a)         (and (set? b) (= (count a) (count b)) (same-elements? a b))
    (sequential? a)  (and (sequential? b) (= (count a) (count b))
                          (if (and (vector? a) (vector? b))
                            (let [n (count a)]
                              (loop [i 0]
                                (or (= i n) (and (same-walk? (nth a i) (nth b i)) (recur (inc i))))))
                            (loop [xs (seq a) ys (seq b)]
                              (or (nil? xs) (and (same-walk? (first xs) (first ys)) (recur (next xs) (next ys)))))))
    :else            (= a b)))

(defn same-value?
  "Are `a` and `b` the same value? `=`, except that byte arrays (`byte[]`
   on the JVM; `Int8Array`, `Uint8Array` and `Uint8ClampedArray` in
   JavaScript), anywhere in a map, set or sequential, compare by their
   bytes: reading the same bytes again gives the same value.

   Only values compare so: a byte array in a query segment or a key, e.g.
   `{:file/hash <bytes>}`, still matches by identity. Use a string (hex,
   base64) for an id or a lookup value."
  [a b]
  ;; `=` first: as fast as it is where the values are equal (the usual
  ;; case), then one walk where it fails, never one per level
  (or (= a b) (same-walk? a b)))

(defn- state-path
  "Where in the registry the canonical state of `:replica` subscription `sub`
   is: the shared one, or that of its own read-set where it is kept apart
   (see `set-apart`)."
  [reg sub]
  (if (contains? (::apart reg) (:reads sub))
    [::apart (:reads sub)]
    [::canonical]))

(defn- shown-paths
  "The stored paths that read paths `paths` come to in a subscriber's own tree
   (`shown`, see `shown-for`): a query is the entity it finds there, under its
   id, and nothing when it finds none."
  [replica shown paths]
  (into #{}
        (mapcat (fn [path]
                  (if-let [i (entity-query replica path)]
                    (let [prefix (subvec (vec path) 0 i)
                          q (nth path i)
                          entity (shown (conj prefix q) nil)
                          k (when (some? entity)
                              (entity-key replica prefix q entity))]
                      (when k (entity-paths path i k)))
                    [path])))
        paths))

(defn- visible-now
  "What `:replica` subscription `sub` may see now: its canonical state (see
   `state-path`) under its read-set, or under `paths` of it, cut down to what
   its own tree shows (`shown`, see `shown-for`), of a query just the entity
   it finds there (see `shown-paths`). `seen` is as for `restrict`, nil to
   start afresh. Returns `[delta seen]`, as `restrict` does."
  ([reg sub shown seen] (visible-now reg sub (:reads sub) shown seen))
  ([reg sub paths shown seen]
   (let [replica (:replica (::opts reg))]
     (restrict replica
               (slice replica
                      (get-in reg (state-path reg sub))
                      (shown-paths replica shown paths))
               shown
               seen))))

(defn- keep-untold
  "`target`, the data subscriber `sub` is to hold, with what `held`, the
   replica state it holds, has at the paths where the canonical state is
   behind: the tree shows what the source has there, and sync has not read it
   yet. The old value is not hidden, so it is not removed; the new one is
   pushed once sync reads it. A value the tree shows otherwise than the
   source, e.g. redacted, is hidden. So is what is outside `own`, what the
   subscription reads in its tree now (see `shown-paths`): an entity its query
   no longer finds is not kept, nor a whole value of which it now reads a
   part."
  [reg sub own held shown target]
  (let [{:keys [replica source] :as opts} (::opts reg)
        canonical (shown-by (as-data replica (get-in reg (state-path reg sub))))
        current (delay (tree-shown opts
                                   (evaluation/from-tree #(evaluation/data-of
                                                            source))))
        held-data (as-data replica held)
        own? (fn [path]
               (some #(and (overlap? % path)
                           (or (<= (count %) (count path))
                               (map? (get-path held-data path nil))))
                     own))
        untold? (fn [path]
                  (let [v (shown path ::absent)]
                    (and (own? path)
                         (= ::absent (get-path target path ::absent))
                         (not= ::absent v)
                         (same-value? v (@current path ::absent))
                         (not (same-value? v (canonical path ::absent))))))]
    (reduce (fn [data path]
              (assoc-path data path (get-path held-data path nil)))
      target
      (filter untold?
        (delta-paths replica (local-delta replica held target))))))

(defn- unread-at?
  "Could the source not be read at read path `path`, or at a part of it? A
   failure above `path` does not count: `path` is then read on its own (see
   `read-at`)."
  [reg path]
  (boolean (some #(and (<= (count path) (count %)) (overlap? path %))
                 (::unread reg))))

(defn- update-for
  "What brings the client of `:replica` subscription `sub` to what its tree
   shows now, after `delta` was merged into its canonical state. Returns
   `{:delta :held :seen}`, `:held` being the replica state the client then
   has, and `:snapshot? true` when `:delta` is to replace what it holds.

   `delta` is cut down to what the tree shows and the read-set covers, of a
   query just the entity it finds in the tree (see `shown-paths`), without
   removals of what the client does not hold. When that leaves the
   client apart from its tree, because something became visible or hidden,
   or a query finds another entity or none, the canonical cells it lacks are
   added, and removals of what it may no longer hold. A cell that would lose
   to an earlier removal is stamped anew. Where the replica cannot bring a
   value back over a removal (a counter or set of an entity that was hidden),
   it is a snapshot.

   Where the source could not be read (see `unread-at?`), the client keeps
   what it holds until it is."
  [reg sub delta]
  (let [replica (:replica (::opts reg))
        state-of (partial merge-delta replica (empty-state replica))
        shown (shown-for (::opts reg) sub)
        own (shown-paths replica shown (:reads sub))
        [cut sent] (restrict replica
                             (if (= own (set (:reads sub)))
                               delta
                               (slice replica (state-of delta) own))
                             shown
                             (:seen sub))
        unread (filterv #(unread-at? reg %) (:reads sub))
        kept (slice replica (merge-delta replica (:held sub) cut) unread)
        [visible seen] (visible-now
                         reg
                         sub
                         (into #{} (remove (set unread)) (:reads sub))
                         shown
                         (when (seq unread) sent))
        full (if (seq unread) (joined replica [visible kept]) visible)
        full-state (state-of full)
        target (as-data replica full-state)
        held-data (as-data replica (:held sub))
        has? (fn [data path] (not= ::absent (get-path data path ::absent)))
        paths (delta-paths replica cut)
        told (filterv #(or (has? held-data %) (has? target %)) paths)
        cut (if (= (count told) (count paths))
              cut
              (slice replica (state-of cut) told))
        held (merge-delta replica (:held sub) cut)
        after (keep-untold reg sub own held shown target)
        plain-after (evaluation/plain identity after)
        ;; both: plain data does not say which entity it is when the id is
        ;; not read, and `local-delta` may not see that a counter is gone
        there? (fn [state]
                 (and (empty? (delta-paths replica
                                           (local-delta replica state after)))
                      (same-value? (evaluation/plain identity
                                                     (as-data replica state))
                                   plain-after)))]
    (if (there? held)
      {:delta cut :held held :seen seen}
      (let [gap (delta-paths replica (local-delta replica held after))
            more (slice replica full-state gap)
            fix (local-delta replica (merge-delta replica held more) after)
            d (joined replica [cut more fix])
            held (merge-delta replica (:held sub) d)]
        (if (there? held)
          {:delta d :held held :seen seen}
          {:delta full :held full-state :seen seen :snapshot? true})))))

(defn- push-replica
  "Push `deltas`, already merged into the canonical states, `{state-path
   delta}` (see `state-path`; empty for none), to every `:replica`
   subscription they can affect, each being told of its own state's. Those
   that satisfy `due?` are brought up to date even if they do not: what a
   tree shows can depend on data outside the subscription's read-set.

   Each push brings the client to exactly what its own scoped tree now shows
   under its read-set: what the change makes visible is sent whole, with the
   cells withheld earlier, what it hides is removed if it had been sent, and
   nothing is said of what the subscriber never received (see
   `update-for`). Returns `[registry messages]`."
  [reg deltas origin due?]
  (let [replica (:replica (::opts reg))
        nothing (joined replica [])
        paths (into {}
                    (map (fn [[at delta]] [at (delta-paths replica delta)]))
                    deltas)]
    (reduce-kv
      (fn [[reg msgs] id sub]
        (let [at (state-path reg sub)
              hit? (affected? (:reads sub) (get paths at []))]
          (if-not (and (replica? sub) (not (:missed? sub)) (or hit? (due? sub)))
            [reg msgs]
            (let [r (evaluation/attempt
                      (::opts reg)
                      {:sub id}
                      #(update-for reg sub (if hit? (get deltas at) nothing)))]
              (cond
                ;; no change to miss: looked at again after the next one
                (and (evaluation/unavailable? r) (not hit?)) [reg msgs]
                ;; nothing pushed; the client is told, and subscribes
                ;; again: `resume` refuses a subscription that missed a
                ;; push, so it gets a snapshot once the tree is back
                (evaluation/unavailable? r)
                  [(assoc-in reg [::subs id :missed?] true)
                   (into msgs (unavailable-msgs sub id (second r)))]
                :else (let [{:keys [held seen snapshot?] d :delta} r
                            base (:version sub)
                            v (inc base)
                            reg (update-in reg
                                           [::subs id]
                                           assoc
                                           :held held
                                           :seen seen)]
                        (if (and (not snapshot?)
                                 (empty? (delta-paths replica d)))
                          [reg msgs]
                          [(assoc-in reg [::subs id :version] v)
                           (conj msgs
                                 (if snapshot?
                                   {:type :snapshot
                                    :sub id
                                    :mode :replica
                                    :version v
                                    :delta d}
                                   (cond-> {:type :push
                                            :sub id
                                            :base base
                                            :version v
                                            :delta d}
                                     (some? origin) (assoc :origin
                                                      origin))))])))))))
      [reg []]
      (::subs reg))))

(defn- behind?
  "Did the source fail to be read (see `read-source`) where subscription
   `sub` reads? The canonical state is behind there."
  [reg sub]
  (let [unread (::unread reg)]
    (boolean (and (seq unread) (affected? (:reads sub) unread)))))

(def ^:private behind-message "Data unavailable: the source could not be read")

(defn- source-read!
  "Throws, as a tree that cannot be read (see `from-tree`), when `sub` is
   `behind?`: a snapshot or digest of the canonical state would be wrong."
  [reg sub]
  (when (behind? reg sub)
    (throw (ex-info behind-message {::unreadable true}))))

(defn- replica-snapshot
  "A snapshot of subscription `id`, which starts what it has been sent
   afresh: `:held` is the replica state its client then has, `:seen` what
   `restrict` returned with it. Returns `[registry message]`."
  [reg id]
  (source-read! reg (get-in reg [::subs id]))
  (let [replica (:replica (::opts reg))
        sub (get-in reg [::subs id])
        [delta seen] (visible-now reg sub (shown-for (::opts reg) sub) nil)]
    [(update-in reg
                [::subs id]
                assoc
                :seen seen
                :held (merge-delta replica (empty-state replica) delta))
     {:type :snapshot
      :sub id
      :mode :replica
      :version (:version sub)
      :delta delta}]))

(defn- inside-value?
  "Is `path` inside a value that `state` stores whole, e.g. `[:posts 1]` where
   `[:posts]` is a list with no declared identity? Replica state holds either
   the whole value or what is below it, not both.

   Below an entity that is found by a query, it is when any entity the query
   could find has such a value there: which one it finds can change."
  [replica state path]
  (let [path (vec path)
        data (as-data replica state)
        whole? (fn [p]
                 (let [v (get-path data p ::absent)]
                   (not (or (= ::absent v) (map? v)))))
        stored #(delta-paths replica (slice replica state [path]))]
    (if (entity-query replica path)
      ;; entities are stored under their id, not under the query
      (boolean (some (fn [p]
                       (and (< (count p) (count path))
                            (every? true?
                                    (map (fn [a b]
                                           (or (= a b)
                                               (and (map? a)
                                                    (map? b)
                                                    (segments-overlap? a b))))
                                      p
                                      path))
                            (whole? p)))
                     (stored)))
      (let [outer (into #{}
                        (comp (map #(subvec path 0 %)) (filter whole?))
                        (range (count path)))]
        ;; a declared collection is no map either, but has no cell of its own
        (boolean (and (seq outer) (some outer (stored))))))))

(defn- set-apart
  "Give read-set `reads` a canonical state of its own (`::apart`) when one of
   its paths is inside a value the shared state stores whole, for another
   subscription (see `inside-value?`). It starts from `held`, what a client
   with that read-set holds, or empty when nil, and is to be read from the
   source. No path of a read-set is below another, so a state of its own
   never holds a value whole above what it reads. Returns the registry."
  [reg reads held]
  (let [replica (:replica (::opts reg))]
    (if (or (contains? (::apart reg) reads)
            (not-any? #(inside-value? replica (::canonical reg) %) reads))
      reg
      (assoc-in reg [::apart reads] (or held (empty-state replica))))))

(defn- read-state
  "Incorporate the source at `paths` into the canonical state at `at` (see
   `state-path`). A path below another of them is covered by it, and read on
   its own only when that one cannot be read. Returns `[registry delta
   failed]`: delta nil when nothing changed, `failed` the paths the source
   could not be read at."
  [reg at paths]
  (let [{:keys [replica] :as opts} (::opts reg)]
    (loop [state (get-in reg at)
           delta nil
           unread #{}
           paths (set paths)]
      (if (empty? paths)
        [(assoc-in reg at state) delta unread]
        (let [outer (into #{} (remove #(below? paths %)) paths)
              [state d failed] (incorporate opts state outer)]
          (recur state
                 (if (and delta d) (joined replica [delta d]) (or d delta))
                 (into unread failed)
                 (into #{} (filter #(below? failed %)) paths)))))))

(defn- read-at
  "Incorporate the source at `paths` into the shared canonical state, except
   inside a value it stores whole, and into the states kept apart that read
   there. A subscription whose reads turn out to be inside such a value is
   set apart (see `set-apart`). The paths the source cannot be read at stay
   unread (`::unread`), the others are read. Returns `[registry deltas]`,
   deltas being `{state-path delta}` of the states that changed."
  [reg paths]
  (let [replica (:replica (::opts reg))
        [reg d failed] (read-state
                         reg
                         [::canonical]
                         (remove #(inside-value? replica (::canonical reg) %)
                           paths))
        before (::apart reg)
        reg (reduce #(set-apart %1 (:reads %2) (:held %2))
              reg
              (filter replica? (vals (::subs reg))))
        [reg deltas failed]
          (reduce (fn [[reg deltas failed] reads]
                    (let [at [::apart reads]
                          [reg d more] (read-state reg
                                                   at
                                                   (if (contains? before reads)
                                                     (filter reads paths)
                                                     reads))]
                      [reg (cond-> deltas d (assoc at d)) (into failed more)]))
            [reg (if d {[::canonical] d} {}) failed]
            (keys (::apart reg)))
        unread (into (reduce disj (set (::unread reg)) paths) failed)]
    [(if (seq unread) (assoc reg ::unread unread) (dissoc reg ::unread))
     deltas]))

(defn- join-deltas
  "`{state-path delta}` maps `a` and `b` as one, `b` merged after `a`."
  [replica a b]
  (merge-with #(joined replica [%1 %2]) a b))

(defn- read-around
  "Incorporate the source wherever the `:replica` subscriptions that `deltas`
   (see `read-at`) can affect read, except at the paths `done` and those that
   are unread. A push shows entities whole, as they are stored, so the
   canonical states may not be behind there. Returns `[registry deltas]`,
   with what changed there in the deltas."
  [reg deltas done]
  (let [replica (:replica (::opts reg))]
    (loop [reg reg
           deltas deltas
           done (into (set done) (::unread reg))]
      (let [changed (into [] (mapcat #(delta-paths replica %)) (vals deltas))
            more (into #{}
                       (comp (filter replica?)
                             (filter #(affected? (:reads %) changed))
                             (mapcat :reads)
                             (remove done))
                       (vals (::subs reg)))]
        (if (empty? more)
          [reg deltas]
          (let [[reg ds] (read-at reg more)]
            (recur reg (join-deltas replica deltas ds) (into done more))))))))

(defn- read-paths
  "Incorporate the source at `paths` (see `read-at`), and around what
   changed there (see `read-around`), except at the paths `later`, and push
   what changed, with `origin`, also to the subscriptions that satisfy
   `due?` (see `push-replica`; default those that read at `paths`). Returns
   `[registry messages]`."
  ([reg paths origin]
   (read-paths reg paths origin #(affected? (:reads %) paths) nil))
  ([reg paths origin due? later]
   (if (empty? paths)
     [reg []]
     (let [[reg d] (read-at reg paths)
           [reg d] (read-around reg d (into (set paths) later))]
       (push-replica reg d origin due?)))))

(defn- replica-reads
  "The paths the registry's `:replica` subscriptions read."
  [reg]
  (into #{} (comp (filter replica?) (mapcat :reads)) (vals (::subs reg))))

(defn- read-earlier
  "Read the source where it could not be read before (`::unread`), except at
   `paths`, and push what changed, without `origin`: the change at hand did
   not cause it. An unread path no subscription reads any more is dropped.
   Returns `[registry messages]`."
  [reg paths]
  (let [paths (set paths)
        reads (replica-reads reg)
        unread (into #{}
                     (filter #(or (contains? paths %) (affected? reads [%])))
                     (::unread reg))
        reg (if (seq unread) (assoc reg ::unread unread) (dissoc reg ::unread))
        earlier (remove paths unread)]
    (read-paths reg earlier nil #(affected? (:reads %) earlier) paths)))

(defn- read-source
  "Bring the canonical state up to date with the source at `paths`, and at
   those it could not be read at before (see `read-earlier`), and push what
   changed, also to the subscriptions that satisfy `due?` (see
   `push-replica`; default none). Returns `[registry messages]`.

   Each path is read on its own. One that cannot be read (see
   `from-tree`), e.g. its database failed, is left as it is and unread,
   for the next time; until then a subscription reading there is `behind?`
   and gets `:unavailable` rather than a snapshot of a stale or partial
   state."
  ([reg paths origin] (read-source reg paths origin (constantly false)))
  ([reg paths origin due?]
   (let [[reg m0] (read-earlier reg paths)
         [reg m1] (read-paths reg paths origin due? nil)]
     [reg (into m0 m1)])))

(defn unread?
  "Is part of the registry's `:source` unread, because it could not be
   read (see `registry`)? With `id`, where subscription `id` reads.
   `read-unread` reads it again."
  ([reg]
   (boolean (seq (::unread reg))))
  ([reg id]
   (if-let [sub (get-in reg [::subs id])] (behind? reg sub) false)))

(defn- catch-up
  "A snapshot for each `:replica` subscription that missed a push or its
   first snapshot and whose client does not retry (see
   `unavailable-msgs`), once its tree builds again. A client that retries
   subscribes again by itself. Takes and returns `[registry messages]`."
  [[reg msgs]]
  (reduce-kv (fn [[reg msgs] id sub]
               ;; a detached one is checked by its digest when it resumes
               (if (or (not (:missed? sub)) (:retry? sub) (:detached-at sub))
                 [reg msgs]
                 (let [r (evaluation/attempt
                           (::opts reg)
                           {:sub id}
                           #(replica-snapshot
                              (update-in reg [::subs id :version] inc)
                              id))]
                   (if (evaluation/unavailable? r)
                     [reg msgs]
                     (let [[reg snap] r]
                       [(update-in reg [::subs id] dissoc :missed?)
                        (conj msgs snap)])))))
             [reg msgs]
             (::subs reg)))

(defn- subscribe-replica
  [reg id {:keys [pattern data scope retry]}]
  (let [opts (::opts reg)]
    (if-not (and (:replica opts) (contains? opts :source))
      [reg
       [(error-msg
          id
          (:error
            (evaluation/error
              :no-replica
              "The registry needs :replica and :source for :replica subscriptions")))]]
      (let [rs (reads pattern opts)
            [reg m0] (read-source (set-apart reg rs nil) rs nil)
            ;; what others read may only now be found to be a whole value
            ;; around these reads
            parted (set-apart reg rs nil)
            [reg m1]
              (if (identical? parted reg) [reg []] (read-source parted rs nil))
            msgs (into m0 m1)
            reg (assoc-in reg
                  [::subs id]
                  (cond-> {:mode :replica
                           :pattern pattern
                           :data data
                           :scope (vec scope)
                           :reads rs
                           :version 1}
                    retry (assoc :retry? true)
                    (:history opts) (assoc :history (:history opts))))
            r (evaluation/attempt (::opts reg)
                                  {:sub id}
                                  #(replica-snapshot reg id))]
        (if (evaluation/unavailable? r)
          ;; subscribed, with no snapshot sent: as if it missed a push. The
          ;; changes its client resends are answered :unavailable, not
          ;; refused as unknown, and its next subscribe gets a snapshot
          [(assoc-in reg [::subs id :missed?] true)
           (into msgs
                 (unavailable-msgs (get-in reg [::subs id]) id (second r)))]
          (let [[reg snap] r] [reg (conj msgs snap)]))))))

;;-----------------------------------------------------------------------------
;; Digests
;;-----------------------------------------------------------------------------

(defn- canon-number [x]
  #?(:clj  (cond
             (integer? x) (str x)
             (and (float? x) (== x (Math/rint x)) (< (Math/abs (double x)) 9.0E15)) (str (long x))
             :else (str x))
     :cljs (if (and (js/Number.isInteger x) (< (js/Math.abs x) 9e15))
             (.toFixed x 0)
             (str x))))

(defn- bytes-hash
  "The length and two 32-bit hashes (FNV-1a, polynomial) of a byte array's
   bytes, unsigned: the same on CLJ and CLJS, in one pass, without a
   string of the bytes."
  [x]
  #?(:clj  (let [^bytes a x n (alength a)]
             (loop [i 0 h1 2166136261 h2 0]
               (if (< i n)
                 (let [b (bit-and (aget a i) 0xff)]
                   (recur (inc i)
                          (bit-and (unchecked-multiply (bit-xor h1 b) 16777619) 0xffffffff)
                          (bit-and (unchecked-add (unchecked-multiply h2 31) b) 0xffffffff)))
                 (str n ":" h1 "-" h2))))
     :cljs (let [a (unsigned-bytes x) n (.-length a)]
             (loop [i 0 h1 2166136261 h2 0]
               (if (< i n)
                 (let [b (aget a i)]
                   (recur (inc i)
                          (unsigned-bit-shift-right (js/Math.imul (bit-xor h1 b) 16777619) 0)
                          (unsigned-bit-shift-right (+ (js/Math.imul h2 31) b) 0)))
                 (str n ":" h1 "-" h2))))))

(defn- canon
  "A string for plain data that is the same on CLJ and CLJS, whatever the
   order of map and set entries."
  [x]
  (cond
    (nil? x)        "n"
    (string? x)     (str "s" (count x) ":" x)
    (keyword? x)    (str "k" (subs (str x) 1))
    (symbol? x)     (str "y" x)
    (boolean? x)    (if x "T" "F")
    (number? x)     (str "d" (canon-number x))
    (uuid? x)       (str "u" x)
    (inst? x)       (str "t" (inst-ms x))
    (tagged-literal? x) (str "#" (:tag x) " " (canon (:form x)))
    (map? x)        (str "{" (apply str (sort (map (fn [[k v]] (str (canon k) "=" (canon v) ",")) x))) "}")
    (set? x)        (str "#{" (apply str (sort (map #(str (canon %) ",") x))) "}")
    (sequential? x) (str "[" (apply str (map #(str (canon %) ",") x)) "]")
    ;; by length and a hash of their bytes
    (byte-array? x) (str "b" (bytes-hash x))
    ;; by type and text, not pr-str, which may print an identity hash
    :else           (str "?" #?(:clj (.getName (class x)) :cljs (pr-str (type x))) ":" x)))

(defn- u32 [x]
  #?(:clj (bit-and x 0xffffffff) :cljs (unsigned-bit-shift-right x 0)))

(defn- mul32 [a b]
  #?(:clj  (bit-and (unchecked-multiply (long a) (long b)) 0xffffffff)
     :cljs (unsigned-bit-shift-right (js/Math.imul a b) 0)))

(defn digest
  "A digest of data, the same on CLJ and CLJS: equal data gives equal
   digests, whatever the order of map and set entries, and collection
   objects count as the vectors of their entries. Byte arrays count as
   their bytes (see `same-value?`). With `handlers` (see
   `sync.edn`), a value with a handler counts as its tagged form, so a
   value and its counterpart on the other platform digest the same. Not
   cryptographic."
  ([x] (digest x nil))
  ([x handlers]
   (let [^String s (canon (cond-> (evaluation/plain identity x)
                            (seq handlers) (sync-edn/tagged handlers false)))
         n (count s)]
     (loop [i 0
            h1 2166136261
            h2 0]
       (if (< i n)
         (let [c #?(:clj (int (.charAt s i))
                    :cljs (.charCodeAt s i))]
           (recur (inc i)
                  (mul32 (bit-xor h1 c) 16777619) ; FNV-1a
                  (u32 (+ (mul32 h2 31) c)))) ; polynomial
         (str (u32 h1) "-" (u32 h2) "-" n))))))

(defn- snapshot-digest
  "Digest of the data a `:replica` subscription would get in a snapshot now."
  [reg sub]
  (source-read! reg sub)
  (let [r (:replica (::opts reg))
        [shown _] (visible-now reg sub (shown-for (::opts reg) sub) nil)]
    (digest (as-data r (merge-delta r (empty-state r) shown))
            (:handlers (::opts reg)))))

(defn- recorded
  "Record every `:push` in `msgs` in its subscription's history."
  [[reg msgs]]
  [(reduce (fn [reg {:keys [type sub] :as msg}]
             (if (and (= :push type) (get-in reg [::subs sub :history]))
               (update-in reg [::subs sub :history] record msg)
               reg))
           reg
           msgs)
   msgs])

(defn- resume
  "Messages that bring a client holding `version` of existing subscription
   `id` up to date without a snapshot: the pushes it missed, then
   `:resumed`. Nil when that is not possible.

   The missed pushes were cut down to the subscriber's tree at the time,
   which may since have changed (`data` is the new one). For a `:replica`
   subscription, `:resumed` carries the digest of the data a snapshot would
   give now; a client whose data differs asks for a `:resync`, which drops
   what it may no longer see."
  [reg id {:keys [pattern mode scope version data]}]
  (let [sub (get-in reg [::subs id])]
    (when (and sub
               (some? version)
               (not (:missed? sub))
               (= pattern (:pattern sub))
               (= (or mode :view) (or (:mode sub) :view))
               (= (vec scope) (vec (:scope sub))))
      (let [missed (cond (= version (:version sub)) []
                         (:history sub) (since (:history sub) version))]
        (when (and missed
                   (or (empty? missed)
                       (= (:version sub) (:version (peek missed)))))
          ;; a digest of a tree that cannot be read now: no resume, and the
          ;; subscribe that follows tells the client it is unavailable
          (let [d (when (replica? sub)
                    (evaluation/attempt
                      (::opts reg)
                      {:sub id}
                      #(snapshot-digest reg (assoc sub :data data))))]
            (when-not (evaluation/unavailable? d)
              (conj missed
                    (cond-> {:type :resumed :sub id :version (:version sub)}
                      (replica? sub) (assoc :digest d))))))))))

(defn unsubscribe
  "Remove subscription `id`. Returns the registry."
  [reg id]
  (update reg ::subs dissoc id))

(defn detach
  "Mark subscription `id` as having lost its connection at time `now` (ms).
   It keeps running and recording its history, so the client can resume it
   by subscribing again with its `:version`, until `expire` removes it.
   Returns the registry."
  [reg id now]
  (if (get-in reg [::subs id])
    (assoc-in reg [::subs id :detached-at] now)
    reg))

(defn expire
  "Remove subscriptions detached more than `ttl` ms before `now`. Returns
   the registry."
  [reg now ttl]
  (update reg ::subs
          (fn [subs]
            (into {} (remove (fn [[_ sub]]
                               (when-let [t (:detached-at sub)]
                                 (> (- now t) ttl))))
                  subs))))

(declare notify*)

(defn- merge-change
  "Merge `delta`, a change from subscription `id`, into the canonical state of
   that subscription, and into each other one what of it fits there: what is
   not inside a value stored whole and, in a state kept apart, is at or below
   its reads. The rest reaches those from the source. Returns `[registry
   deltas]`, as `read-at` does."
  [reg id delta]
  (let [replica (:replica (::opts reg))
        own (some->> (get-in reg [::subs id])
                     (state-path reg))
        paths (delta-paths replica delta)
        whole (merge-delta replica (empty-state replica) delta)]
    (reduce
      (fn [[reg deltas] [k reads :as at]]
        (let [state (get-in reg at)
              fits? (fn [path]
                      (and (or (= ::canonical k)
                               (contains? reads path)
                               (below? reads path))
                           (not (inside-value? replica state path))))
              all? (or (= own at) (every? fits? paths))
              part (if all? delta (slice replica whole (filterv fits? paths)))
              part-paths (delta-paths replica part)]
          ;; a slice also holds what is above its paths, which may not fit
          (if (or (empty? part-paths) (not (or all? (every? fits? part-paths))))
            [reg deltas]
            [(assoc-in reg at (merge-delta replica state part))
             (assoc deltas at part)])))
      [reg {}]
      (cons [::canonical] (map #(vector ::apart %) (keys (::apart reg)))))))

(defn commit
  "Apply an accepted proposal, after your accept function persisted it.
   Merges its delta into the current canonical state (merging is
   commutative, so changes committed in between are kept), re-reads the
   source at its paths and where `:replica` subscriptions read, to pick up
   anything your storage changed, brings every `:replica` subscriber to what
   its own tree now shows (see `notify`), and acks the change. Returns
   `[registry messages]`."
  [reg {:keys [sub change-id delta paths]}]
  (let [{:keys [replica]} (::opts reg)
        ;; what could not be read before is read last, without the origin
        earlier (reduce disj (set (::unread reg)) paths)
        now (reduce disj (into (replica-reads reg) paths) earlier)
        [reg deltas] (merge-change reg sub delta)
        ;; read before anything is pushed: a push shows entities whole, as
        ;; they are stored
        [reg stored] (read-at reg now)
        [reg m1] (push-replica reg
                               (join-deltas replica deltas stored)
                               change-id
                               (constantly true))
        [reg m2] (read-earlier reg now)]
    (recorded (catch-up [reg
                         (-> m1
                             (into m2)
                             (conj
                               {:type :ack :sub sub :change-id change-id}))]))))

(defn reject
  "Refuse a proposal. Returns `[registry messages]` with a `:reject` for the
   client that made it."
  [reg {:keys [sub change-id]} err]
  (if (and (= :unavailable (:type err)) (not (get-in reg [::subs sub :retry?])))
    ;; see `unavailable-msgs`: such a client keeps the change pending
    [reg []]
    [reg [{:type :reject :sub sub :change-id change-id :error err}]]))

(defn message-problem
  "Why client message `msg` is malformed, or nil. A message is a map:
   anything else, including a list or other sequence of any length or
   content, is malformed, and is never read as a map. `handle` refuses a
   malformed message with a `:bad-message` error instead of failing on it;
   use it for messages handled elsewhere, e.g. `:change`."
  [msg]
  (if-not (map? msg)
    "a message is a map"
    ;; only now: destructuring reads a sequence as key/value pairs, and
    ;; throws on an odd number of them
    (let [{:keys [type mode scope version retry]} msg]
      (cond (not (keyword? type)) ":type is a keyword"
            (and (= :subscribe type) (not (contains? msg :pattern)))
              "a :subscribe has a :pattern"
            (not (contains? #{nil :view :replica} mode))
              ":mode is :view or :replica"
            (not (or (nil? scope) (sequential? scope)))
              ":scope is a vector of keys"
            (not (or (nil? version) (int? version))) ":version is an integer"
            (not (contains? #{nil true false} retry)) ":retry is a boolean"
            :else nil))))

;;=============================================================================
;; Client
;;=============================================================================

(defn client
  "An empty client: the views of its subscriptions. A plain value, updated
   with `receive` and, for `:replica` subscriptions, `change`.

   Options:
   - `:delta`   — `ViewDelta` implementation, the same as the server's
                  (default `replace-delta`)
   - `:replica` — this client's `Replica`, for `:replica` subscriptions,
                  with its own `:actor` and the server's layout options
   - `:handlers` — `sync.edn` handlers, the same as the registry's"
  ([]
   (client {}))
  ([{:keys [delta replica handlers] :or {delta replace-delta}}]
   {::delta    delta
    ::handlers handlers
    ::replica  replica
    ::views   {}}))

(defn view
  "The client's view of subscription `id`.

   - `:view` mode: `{:version :result}`
   - `:replica` mode: `{:mode :replica :version :state :pending}`, where
     `:state` is the confirmed replica state and `:pending` the local
     changes not yet acked, `{change-id delta}`

   Plus `:error` when the last message was an error and `:stale? true` when
   a push did not match the version held and a `resync` is needed."
  [c id]
  (get-in c [::views id]))

(defn- replica-state
  "Confirmed state with the pending changes merged on top."
  [c id]
  (let [r (::replica c)
        {:keys [state pending]} (view c id)]
    (reduce #(merge-delta r %1 %2) state (vals pending))))

(defn replica-data
  "Data of `:replica` subscription `id`, pending local changes included:
   what the subscription's pattern runs against on the client."
  [c id]
  (as-data (::replica c) (replica-state c id)))

(defn change
  "A local edit of `:replica` subscription `id`: the user turned
   `(replica-data c id)` into `after`. Returns `[client message]`; the
   message, `{:type :change :sub :change-id :delta}`, goes to the server,
   and the change stays pending until the server acks or rejects it.
   Message is nil when the edit changes nothing.

   `paths`, optional, are where `after` differs, e.g.
   `[[:posts {:post/id 1}]]`: only they are compared, which matters for
   large replicas."
  ([c id change-id after]
   (change c id change-id after nil))
  ([c id change-id after paths]
   (let [r (::replica c)
         d (if paths
             (local-delta r (replica-state c id) after paths)
             (local-delta r (replica-state c id) after))]
     (if (empty? (delta-paths r d))
       [c nil]
       [(assoc-in c [::views id :pending change-id] d)
        {:type :change :sub id :change-id change-id :delta d}]))))

(defn restore
  "Put back a view of subscription `id` saved earlier (see `view`), e.g.
   from a `Store` after a restart."
  [c id v]
  (assoc-in c [::views id] v))

(defn forget
  "Drop the client's view of subscription `id`."
  [c id]
  (update c ::views dissoc id))

(defn stale
  "Ids of the subscriptions that need a `resync`."
  [c]
  (set (for [[id v] (::views c) :when (:stale? v)] id)))

(defn receive
  "Apply a server message to the client. Returns the client.

   A push applies only to the exact version it was computed from; otherwise
   the view is marked stale and keeps its last result. An `:ack` or
   `:reject` ends a pending change; a rejected change is dropped, which
   rolls it back."
  [c {:keys [type sub] :as msg}]
  (case type
    :snapshot
    (if (= :replica (:mode msg))
      (let [r (::replica c)]
        (assoc-in c [::views sub] {:mode    :replica
                                   :version (:version msg)
                                   :state   (merge-delta r (empty-state r) (:delta msg))
                                   :pending (or (:pending (view c sub)) {})}))
      (assoc-in c [::views sub] (select-keys msg [:version :result])))

    :push
    (let [{:keys [version stale?] :as v} (view c sub)]
      (cond
        (not (and (some? version) (not stale?) (= version (:base msg))))
        (assoc-in c [::views sub :stale?] true)

        (= :replica (:mode v))
        (-> c
            (update-in [::views sub] dissoc :error)
            (assoc-in [::views sub :version] (:version msg))
            (update-in [::views sub :state] #(merge-delta (::replica c) % (:delta msg))))

        :else
        (assoc-in c [::views sub] {:version (:version msg)
                                   :result  (patch (::delta c) (:result v) (:delta msg))})))

    :resumed
    (let [v (view c sub)]
      (cond
        (nil? v)
        c

        ;; a replica that differs from what a snapshot would give now, e.g.
        ;; holding what its tree no longer shows: needs a resync
        (and (= :replica (:mode v))
             (contains? msg :digest)
             (not= (:digest msg) (digest (as-data (::replica c) (:state v)) (::handlers c))))
        (assoc-in c [::views sub :stale?] true)

        :else
        (update-in c [::views sub] dissoc :stale?)))

    (:ack :reject)
    (if (view c sub)
      (update-in c [::views sub :pending] dissoc (:change-id msg))
      c)

    :error
    (assoc-in c [::views sub :error] (:error msg))

    c))

^:rct/test
(comment
  (def db (atom {:posts [{:id 1 :title "Hello"}]}))
  (def pattern '{:posts ?posts})

  ;; subscribe -> snapshot
  (def step1 (subscribe (registry) :s1 {:pattern pattern :data #(deref db)}))
  (second step1)
  ;=> [{:type :snapshot :sub :s1 :version 1 :result '{posts [{:id 1 :title "Hello"}]}}]

  ;; nothing changed -> no messages
  (second (notify (first step1))) ;=> []

  ;; the user changes the data, then notifies
  (swap! db update :posts conj {:id 2 :title "World"})
  (def step2 (notify (first step1) {:origin :c1}))
  (-> step2 second first (select-keys [:type :base :version :origin]))
  ;=> {:type :push :base 1 :version 2 :origin :c1}

  ;; client applies snapshot then push
  (def c (reduce receive (client) (concat (second step1) (second step2))))
  (view c :s1)
  ;=> {:version 2 :result '{posts [{:id 1 :title "Hello"} {:id 2 :title "World"}]}}

  ;; a push for the wrong base marks the view stale, keeping its result
  (def c2 (receive c {:type :push :sub :s1 :base 5 :version 6 :delta {:replace {}}}))
  (stale c2) ;=> #{:s1}
  (:result (view c2 :s1)) ;=> (:result (view c :s1))

  ;; resync sends a fresh snapshot that clears it
  (def step3 (resync (first step2) :s1))
  (-> step3 second first (select-keys [:type :version])) ;=> {:type :snapshot :version 3}
  (stale (reduce receive c2 (second step3))) ;=> #{}

  ;; invalid pattern -> error, not registered
  (let [[reg msgs] (subscribe (registry) :bad {:pattern '{:a (? :nope)} :data {}})]
    [(subscriptions reg) (-> msgs first :error :type)])
  ;=> [#{} :invalid-pattern]

  ;; a match error is reported once, then the result arrives as a snapshot
  (def flag (atom {:a {:b 1}}))
  (def e1 (subscribe (registry) :s2 {:pattern '{:a {:b ?b}} :data #(deref flag)}))
  (reset! flag {:a 1})
  (def e2 (notify (first e1)))
  (-> e2 second first ((juxt :type (comp :type :error)))) ;=> [:error :match-failure]
  (second (notify (first e2))) ;=> []
  (reset! flag {:a {:b 2}})
  (-> (notify (first e2)) second first (select-keys [:type :base :version]))
  ;=> {:type :push :base 1 :version 2}

  (second (resync (registry) :nope))
  ;=>> [{:type :error :sub :nope :error {:type :unknown-subscription}}]

  (subscriptions (unsubscribe (first step1) :s1)) ;=> #{}

  ;; handle: the same operations as client messages
  (let [[reg msgs] (handle (registry) {:type :subscribe :sub :h :pattern '{:a ?a}} {:data {:a 1}})]
    [(map :type msgs)
     (subscriptions (first (handle reg {:type :unsubscribe :sub :h})))
     (-> (handle reg {:type :bogus :sub :h}) second first :error :type)])
  ;=> [[:snapshot] #{} :unknown-message]

  ;; :changes skips subscriptions they cannot affect
  (def src (atom {:posts {1 {:title "a"} 2 {:title "b"}}}))
  (def runs (atom 0))
  (def data #(do (swap! runs inc) @src))
  (def r0 (-> (registry)
              (subscribe :p1 {:pattern '{:posts {1 ?p}} :data data}) first
              (subscribe :p2 {:pattern '{:posts {2 ?p}} :data data}) first))
  (reset! runs 0)
  (swap! src assoc-in [:posts 2 :title] "B")
  (let [[_ msgs] (notify r0 {:changes [[:posts 2]]})]
    [@runs (map :sub msgs)])
  ;=> [1 [:p2]]

  ;; with a history, a reconnecting client catches up without a snapshot
  (def feed (atom {:n 0}))
  (def h0 (first (subscribe (registry {:history (memory-history)}) :f
                            {:pattern '{:n ?n} :data #(deref feed)})))
  (def h1 (reduce (fn [reg i] (swap! feed assoc :n i) (first (notify reg))) h0 [1 2 3]))
  (map :type (second (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 2})))
  ;=> [:push :push :resumed]
  (map (juxt :base :version) (butlast (second (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 2}))))
  ;=> [[2 3] [3 4]]
  ;; already up to date
  (second (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 4}))
  ;=> [{:type :resumed :sub :f :version 4}]
  ;; an unknown version, or a different pattern, gets a snapshot
  (map :type (second (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 99}))) ;=> [:snapshot]
  (map :type (second (subscribe h1 :f {:pattern '{:n ?m} :data #(deref feed) :version 4}))) ;=> [:snapshot]
  ;; without a history, only an up-to-date client resumes
  (def nh (reduce (fn [reg i] (swap! feed assoc :n i) (first (notify reg)))
                  (first (subscribe (registry) :f {:pattern '{:n ?n} :data #(deref feed)}))
                  [4 5]))
  (map :type (second (subscribe nh :f {:pattern '{:n ?n} :data #(deref feed) :version 2}))) ;=> [:snapshot]

  ;; detached subscriptions live until they expire
  (def d0 (detach h1 :f 1000))
  (subscriptions (expire d0 5000 10000)) ;=> #{:f}
  (subscriptions (expire d0 20000 10000)) ;=> #{}
  ;; resuming clears the detachment
  (:detached-at (get-in (first (subscribe d0 :f {:pattern '{:n ?n} :data #(deref feed) :version 4})) [::subs :f]))
  ;=> nil
  )

(def run
  "`sg.flybot.lasagna.sync.evaluation/run`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.evaluation/run)

(defn refusal
  "The answer to client message `msg`, judged as it came, when it is
   malformed (see `message-problem`); nil when it is well formed. `msg` may
   be anything, also what is no map.

   The answer is a server message with a `:bad-message` error: an `:error`,
   whose `:sub` is nil when `msg` is not a map. For a malformed `:change`,
   `change-answer` says which: `:reject`, with the `:change-id`, so that the
   client ends its pending change, where the caller has an accept step; or
   `:error`, as for any other message, where it has none."
  [msg change-answer]
  (when-let [problem (message-problem msg)]
    (let [err {:type :bad-message :message problem}
          sub (when (map? msg) (:sub msg))]
      (if (and (map? msg) (= :change (:type msg)) (= :reject change-answer))
        {:type :reject :sub sub :change-id (:change-id msg) :error err}
        (error-msg sub err)))))

(defn- allowed-at?
  "`write-allowed?`'s rule, for `v`, the source's value at `path`."
  [shown source after path v]
  (if (not= ::absent v)
    (let [s (shown path ::absent)]
      (or (same-value? v s)
          ;; the delete exception. A path ending in a query is taken to
          ;; be an entity; sync does not know the replica's collections.
          ;; That is safe because the entity must be gone from `after`:
          ;; a tombstone that removes nothing (stamped in the past, in an
          ;; undeclared collection, or followed by a re-create) leaves
          ;; it there, and the strict rule above applies
          (and (map? (peek path)) (map? s)
               (= ::absent (get-path after path ::absent)))))
    (let [deepest (loop [p (pop (vec path))]
                    (if (or (empty? p) (not= ::absent (source p ::absent)))
                      p
                      (recur (pop p))))]
      (or (empty? deepest) (not= ::absent (shown deepest ::absent))))))

(defn- write-allowed?
  "May a subscriber change `path`? The rule for reads, applied to writes:
   where the unrestricted source has a value at `path`, the subscriber's
   tree must show exactly that value, so a write never replaces anything
   the tree hides or shows differently. Both are read now (`shown` and
   `source`, see `shown-by`), so they differ only where the role does,
   not because a concurrent change is not committed yet. They are read
   one after the other, though, and a change stored in between, e.g. by
   another subscriber's accept, would make them differ: so a refusal
   reads the source again, and when it is not what the check started
   from, checks again, up to `write-checks` times. One exception:
   an entity (a path ending in a query, e.g. `[:posts {:post/id 1}]`) the
   tree shows may be removed (`after` has nothing there) even if the tree
   hides some of its fields, since a delete reveals and writes nothing
   hidden; whether this subscriber may delete it is for the accept
   function. Where the source has nothing at `path` (a new entity or
   attribute), the deepest part of `path` it has, the entity or
   collection it goes in, must be shown; what may be created is then for
   the accept function, e.g. through `wrap-mutable` collections in the
   subscriber's tree."
  [shown source after path]
  (loop [n 1]
    (let [v (source path ::absent)]
      (or (allowed-at? shown source after path v)
          (if (and (< n write-checks) (not (same-value? v (source path ::absent))))
            (recur (inc n))
            false)))))

(defn diff
  "Delta turning `old` into `new` with `ViewDelta` `d`, or nil when they are
   equal."
  [d old new]
  (when-not (same-value? old new)
    (-diff d old new)))

(defn- refresh
  "Re-run a subscription. Returns `[sub message-or-nil]`.

   - error, same as last time           -> no message
   - error                              -> :error, last result kept
   - no result sent yet, or `snapshot?` -> :snapshot
   - result unchanged                   -> no message
   - result changed                     -> :push with a delta from the last
                                           sent result"
  [opts sub id {:keys [snapshot? origin]}]
  (let [{:keys [result error]} (evaluation/evaluate (:matcher sub)
                                                    (:data sub)
                                                    (assoc opts
                                                      ::context {:sub id}))]
    (cond error (if (= error (:error sub))
                  [sub nil]
                  [(assoc sub :error error) (error-msg id error)])
          (or snapshot? (not (contains? sub :result)))
            (let [sub (-> sub
                          (dissoc :error)
                          (assoc :result result)
                          (update :version inc))]
              [sub (snapshot-msg id sub)])
          :else (let [sub (dissoc sub :error)
                      delta (diff (:delta opts) (:result sub) result)]
                  (if (nil? delta)
                    [sub nil]
                    (let [base (:version sub)
                          sub (assoc sub
                                :result result
                                :version (inc base))]
                      [sub
                       (cond-> {:type :push
                                :sub id
                                :base base
                                :version (:version sub)
                                :delta delta}
                         (some? origin) (assoc :origin origin))]))))))

(defn subscribe
  "Add subscription `id` and evaluate it once. Returns `[registry messages]`,
   normally one `:snapshot`, or an `:error` when the pattern is invalid (the
   subscription is then not added) or does not match yet.

   Subscription:
   - `:pattern` — the pattern
   - `:data`    — the subscriber's own data tree, or a no-arg function
                  returning it (e.g. rebuilding a role tree from a session).
                  Structural authorization applies exactly as for a pull.
   - `:mode`    — `:view` (default) or `:replica`
   - `:scope`   — `:replica` only: the path in `:data` the subscription
                  works in, e.g. `[:member]`. The pattern and all replica
                  paths are relative to it, so every role shares the
                  canonical layout of the registry's `:source`.

   - `:version` — the version the client already holds, when it is
                  reconnecting. If the subscription still exists with the
                  same pattern, mode and scope, and its history reaches
                  back, the client gets the pushes it missed and a
                  `:resumed` message instead of a snapshot.
   - `:retry`   — true when the client sends again a subscription or
                  change answered `:unavailable`, as `sync.connection`
                  does. A `:replica` subscription whose tree cannot be
                  built is otherwise told nothing, and caught up with a
                  snapshot once it can be (see #51).

   A `:view` subscription is sent results and `ViewDelta`s. A `:replica`
   subscription is sent the canonical replica state under its read-set,
   then replica deltas, each cut down to what its own scoped tree shows;
   the client runs the pattern locally. Whatever others subscribe to, and in
   whatever order, it is only sent what its tree shows at or below its
   read-set: one that asks for one item of a list, by position or by query,
   gets that item's data alone, and one that asks for the whole list gets
   all of it, as one value when the list has no declared identity.

   An existing subscription with the same id is otherwise replaced."
  [reg id {:keys [pattern data mode retry] :as sub-opts}]
  (let [opts (::opts reg)
        resumed (resume reg id sub-opts)
        {:keys [matcher] :as compiled} (when-not resumed
                                         (evaluation/compile* pattern opts))
        ;; a :replica pattern runs on the client; an invalid one fails the
        ;; same way on any data, so try it once on none
        checked
          (when (and matcher (= :replica mode))
            (evaluation/evaluate matcher {} (assoc opts ::context {:sub id})))
        reg (if resumed reg (update reg ::subs dissoc id))]
    (cond resumed (let [reg (update-in reg
                                       [::subs id]
                                       #(-> %
                                            (assoc :data data
                                                   :retry? (boolean retry))
                                            (dissoc :detached-at)))
                        sub (get-in reg [::subs id])]
                    (if (replica? sub)
                      [reg resumed]
                      ;; a :view subscription follows its new tree at once: a push of
                      ;; the difference before :resumed, or an error after it
                      (let [[sub msg] (refresh opts sub id {})
                            reg (assoc-in reg [::subs id] sub)
                            done (assoc (peek resumed) :version (:version sub))]
                        (case (:type msg)
                          :push (let [[reg _] (recorded [reg [msg]])]
                                  [reg (conj (pop resumed) msg done)])
                          :error [reg (conj (pop resumed) done msg)]
                          [reg resumed]))))
          (not matcher) [reg [(error-msg id (:error compiled))]]
          (= :invalid-pattern
             (-> checked
                 :error
                 :type))
            [reg [(error-msg id (:error checked))]]
          (= :replica mode) (recorded (subscribe-replica reg id sub-opts))
          :else (let [sub (cond-> {:pattern pattern
                                   :data data
                                   :matcher matcher
                                   :version 0
                                   :reads (reads pattern opts)}
                            (:history opts) (assoc :history (:history opts)))
                      [sub msg] (refresh opts sub id {})]
                  (if (= :invalid-pattern (get-in sub [:error :type]))
                    [reg [msg]]
                    [(assoc-in reg [::subs id] sub) [msg]])))))

(defn- resync*
  [reg id opts]
  (let [reg (if (contains? opts :data)
              (cond-> reg
                (get-in reg [::subs id]) (assoc-in [::subs id :data]
                                           (:data opts)))
              reg)
        sub (get-in reg [::subs id])]
    (cond (nil? sub) [reg
                      [(error-msg id
                                  (:error (evaluation/error
                                            :unknown-subscription
                                            (str "No subscription "
                                                 (pr-str id)))))]]
          (replica? sub) (let [r (evaluation/attempt
                                   (::opts reg)
                                   {:sub id}
                                   #(replica-snapshot
                                      (update-in reg [::subs id :version] inc)
                                      id))]
                           (if (evaluation/unavailable? r)
                             [(assoc-in reg [::subs id :missed?] true)
                              (unavailable-msgs sub id (second r))]
                             (let [[reg snap] r]
                               [(update-in reg [::subs id] dissoc :missed?)
                                [snap]])))
          :else (let [[sub msg] (refresh (::opts reg) sub id {:snapshot? true})]
                  [(assoc-in reg [::subs id] sub) [msg]]))))

(defn- notify*
  [reg changes origin]
  (let [opts (::opts reg)
        [reg msgs] (reduce-kv
                     (fn [[reg msgs] id sub]
                       (if (or (replica? sub)
                               (not (affected? (:reads sub) changes)))
                         [reg msgs]
                         (let [[sub msg] (refresh opts sub id {:origin origin})]
                           [(assoc-in reg [::subs id] sub)
                            (cond-> msgs msg (conj msg))])))
                     [reg []]
                     (::subs reg))
        ;; replica subscriptions: re-read the source under their read-sets,
        ;; and look at their trees, which may show more or less than before
        ;; though nothing under their read-sets changed
        due? (fn [sub]
               (affected? (map (partial into (:scope sub)) (:reads sub))
                          changes))
        replica-paths (into
                        #{}
                        (comp (filter replica?) (filter due?) (mapcat :reads))
                        (vals (::subs reg)))]
    (let [[reg more] (read-source reg replica-paths origin due?)]
      [reg (into msgs more)])))

(declare resync*)

(defn notify
  "Tell sync that data may have changed. Re-runs the subscriptions and returns
   `[registry messages]`: a `:push` for each changed result, plus `:snapshot`
   or `:error` messages where those apply.

   A `:replica` subscription's client is brought to exactly what its own
   scoped tree now shows under its read-set: an entity or field the change
   makes visible is sent whole, one it hides is removed if it had been sent,
   and nothing is said of what the subscriber never received. That holds too
   when the change itself is outside the read-set, e.g. a membership that
   decides which cards the tree shows. Only where the source cannot be read
   does the client keep what it holds, until it can.

   So too for a query, e.g. `{{:slug \"x\"} ?p}`: when it no longer finds the
   entity the client was sent, that entity is removed, and if it now finds
   another, that one is sent whole. The client never keeps, or is sent, data
   of an entity its queries do not find, whatever others subscribe to.

   Options:
   - `:changes` — paths that changed, as for `affected?`, in the
                  subscribers' trees (with `?_` for a role, say). Only
                  subscriptions whose read-set they can affect are re-run;
                  for `:replica` subscriptions, the source is re-read under
                  their read-sets. Name what became visible or hidden too.
                  Omitted or nil means unknown: everything
                  is re-run. `[]` re-runs nothing, but reads the source
                  again where it could not be read before (see
                  `registry`'s `:source`), e.g. from a periodic task.
   - `:origin`  — id of the change that caused this, copied into every push
                  so the client that made it can recognise its own change."
  ([reg] (notify reg {}))
  ([reg {:keys [changes origin]}]
   (recorded (catch-up (notify* reg changes origin)))))

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom
                [{:post/id 1 :title "T" :meta {:lang "en"} :published false}])
           [reg _] (subscribe (registry {:replica (rep "server")
                                         :source (fn [] {:posts @db})})
                              :s
                              {:pattern '{:posts ?all}
                               :mode :replica
                               :data (fn [] {:posts (filterv :published @db)})})
           _ (swap! db assoc-in [0 :published] true)
           [_ m1] (notify reg)]
       (mapv (fn [m] [(:type m)
                      (vec (sort-by pr-str
                                    (delta-paths (rep "x") (:delta m))))])
         m1))
     [[:push
       [[:posts {:post/id 1} :meta :lang] [:posts {:post/id 1} :post/id]
        [:posts {:post/id 1} :published] [:posts {:post/id 1} :title]]]])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom [{:post/id 1 :title "T" :open false}])
           tree (fn []
                  {:posts (mapv #(if (:open %) % (assoc % :title "***")) @db)})
           [reg m0] (subscribe
                      (registry {:replica (rep "server")
                                 :source (fn [] {:posts @db})})
                      :s
                      {:pattern '{:posts ?all} :mode :replica :data tree})
           _ (swap! db assoc-in [0 :open] true)
           [_ m1] (notify reg)
           c (reduce receive (client {:replica (rep "c")}) (concat m0 m1))]
       (vec (:posts (evaluation/plain identity (replica-data c :s)))))
     [{:post/id 1 :title "T" :open true}])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom [{:post/id 1 :title "T"}])
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] {:posts @db})})
                               :s
                               {:pattern '{:posts ?all}
                                :mode :replica
                                :scope [:member]
                                :data (fn [] {:member {:posts @db}})})
           _ (swap! db assoc-in [0 :title] "T2")
           [_ m1] (notify reg {:changes [[:member :posts {:post/id 1}]]})
           c (reduce receive (client {:replica (rep "c")}) (concat m0 m1))]
       (mapv :title (:posts (evaluation/plain identity (replica-data c :s)))))
     ["T2"])
  ;=> true
)

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           broken (reify
                    clojure.lang.ILookup
                      (valAt [_ _] (throw (ex-info "database down" {})))
                      (valAt [_ _ _] (throw (ex-info "database down" {}))))
           [_ m] (subscribe (registry {:replica (rep "server")
                                       :source (fn [] broken)
                                       :on-unavailable (fn [_ _] nil)})
                            :s
                            {:pattern '{:posts {{:slug "x"} ?p}}
                             :data (fn [] {:posts [{:post/id 1 :slug "x"}]})
                             :mode :replica
                             :retry true})]
       (mapv :type m))
     [:error])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           pat '{:posts {{:slug "x"} ?p {:slug "z"} ?q}}
           db (atom {:posts [{:post/id 1 :slug "x" :title "A"}]})
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] @db)})
                               :s
                               {:pattern pat :data (fn [] @db) :mode :replica})
           _ (reset! db {:posts [{:post/id 1 :slug "z" :title "A"}]})
           [_ m1] (notify reg)
           c (reduce receive (client {:replica (rep "me")}) (concat m0 m1))]
       (evaluation/plain identity (:result (run pat (replica-data c :s)))))
     '{p nil q {:post/id 1 :slug "z" :title "A"}})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom {:posts [{:post/id 1 :slug "x" :title "A"}]})
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] @db)})
                               :s
                               {:pattern '{:posts {{:slug "x"} ?p}}
                                :data (fn [] {:member @db})
                                :scope [:member]
                                :mode :replica})
           _ (reset! db {:posts [{:post/id 1 :title "A"}]})
           [_ m1] (notify reg {:changes [[:member :posts {:post/id 1}]]})
           c (reduce receive (client {:replica (rep "me")}) (concat m0 m1))]
       (vec (:posts (evaluation/plain identity (replica-data c :s)))))
     [])
  ;=> true
)

(defn read-unread
  "Read the registry's `:source` again where it could not be read before
   (see `unread?`), and push what changed. Returns `[registry messages]`.
   With `id`, only where subscription `id` reads, e.g. before a change of
   its: a path that always fails is then not read again for everyone
   else's changes."
  ([reg]
   (notify reg {:changes []}))
  ([reg id]
   (let [sub   (get-in reg [::subs id])
         paths (when sub (filterv #(affected? (:reads sub) [%]) (::unread reg)))]
     (recorded (catch-up (read-paths reg paths nil))))))

(defn resync
  "Send subscription `id` a fresh snapshot, e.g. after the client reports a
   version mismatch. Returns `[registry messages]`.

   Options:
   - `:data` — a new data tree for the subscriber, e.g. after its role
               changed (not needed when `:data` is a function)"
  ([reg id]
   (resync reg id {}))
  ([reg id opts]
   (recorded
    (catch-up
     (let [[reg m0] (read-source reg nil nil)
           [reg m1] (resync* reg id opts)]
       [reg (into m0 m1)])))))

(defn resync-where
  "`resync` every subscription whose id satisfies `pred`, e.g. those of a
   session whose role changed. A `:replica` client replaces its state with
   the snapshot, so it drops whatever its tree no longer shows. Returns
   `[registry messages]`.

   Options: as for `resync`; `:data` may also be a fn of the subscription
   id returning its new tree."
  ([reg pred]
   (resync-where reg pred {}))
  ([reg pred {:keys [data] :as opts}]
   ;; the source is read once, not once per subscription
   (recorded
    (catch-up
     (reduce (fn [[reg msgs] id]
               (let [opts (if (fn? data) (assoc opts :data (data id)) opts)
                     [reg more] (resync* reg id opts)]
                 [reg (into msgs more)]))
             (read-source reg nil nil)
             (filter pred (keys (::subs reg))))))))

(defn propose
  "Prepare a change from a `:replica` client: `{:change-id :delta}` from
   subscription `id`. Merges it into a copy of the canonical state and
   returns `{:proposal p}` or `{:error e}`. Nothing changes yet: hand the
   proposal to your accept function, then `commit` or `reject` it.

   The proposal:
   - `:sub`, `:scope`, `:change-id`, `:delta`
   - `:actor`  — the replica actor the delta names. Unverified: any client
                 can claim any actor, so tie it to the session in your
                 accept function if it matters
   - `:tree`   — the subscriber's own data tree under its scope; persist
                 through it (e.g. its collections) so that your usual
                 authorization applies to the write
   - `:paths`  — canonical paths whose value the change actually alters
                 (an edit that lost to a later one alters nothing)
   - `:removed` — those of `:paths` the change removes. A path ending in a
                 query, e.g. `[:posts {:post/id 1}]`, deletes that entity:
                 delete it through `:tree`'s collection, so that your
                 authorization decides whether this subscriber may
   - `:before` / `:after` — canonical data before and after the change

   Refused before your accept function sees them:
   - `:invalid-delta` (or e.g. `:clock-drift`) — a delta the `Replica`'s
     `validate` refuses: malformed cells, `?_` segments, cells at or above
     a collection, and the like
   - `:forbidden` — a path not at or below the subscription's read-set, or
     one whose current value the subscriber's tree does not show exactly:
     a field its role hides or redacts, anything of an entity it does not
     see, a collection it filters. Deleting an entity it sees passes even
     when its role hides some fields. A new entity or attribute under
     something the tree shows passes; deciding about those, and anything
     finer such as ownership, is for your accept function."
  [reg id {:keys [change-id delta]}]
  (let [{:keys [replica check]} (::opts reg)
        sub (get-in reg [::subs id])]
    (cond
      (nil? sub) (evaluation/error :unknown-subscription
                                   (str "No subscription " (pr-str id)))
      (not (replica? sub))
        (evaluation/error
          :not-replica
          (str "Subscription " (pr-str id) " is not a :replica subscription"))
      :else
        (let [{verr :error actor :actor} (validate replica delta)]
          (if-let [err (or verr (when check (check delta)))]
            {:error err}
            (let [state (get-in reg (state-path reg sub))
                  before (as-data replica state)
                  after (as-data replica (merge-delta replica state delta))
                  paths (delta-paths replica delta)
                  opts (::opts reg)
                  tree (delay (evaluation/attempt opts {:sub id} #(scoped sub)))
                  source (delay (evaluation/attempt opts
                                                    {:sub id}
                                                    #(evaluation/from-tree
                                                       (fn []
                                                         (evaluation/data-of
                                                           (:source opts))))))
                  ;; the checks read the tree and the source: one that cannot
                  ;; be read now makes the change :unavailable, not :forbidden
                  allowed (delay (evaluation/attempt
                                   opts
                                   {:sub id}
                                   #(every? (partial write-allowed?
                                                     (tree-shown opts @tree)
                                                     (tree-shown opts @source)
                                                     after)
                                            paths)))]
              (cond
                (not-every? (fn [p]
                              (some #(covers? % p before after) (:reads sub)))
                            paths)
                  (evaluation/error
                    :forbidden
                    "Change outside the subscription's read-set")
                ;; `before` is the canonical state, behind where the source
                ;; could not be read: `:paths` could come out empty, and the
                ;; change be acked without being saved
                (behind? reg sub) (evaluation/error :unavailable behind-message)
                (evaluation/unavailable? @tree) {:error (second @tree)}
                (evaluation/unavailable? @source) {:error (second @source)}
                (evaluation/unavailable? @allowed) {:error (second @allowed)}
                (not @allowed)
                  (evaluation/error
                    :forbidden
                    "Change to what the subscriber's tree does not show as it is")
                :else (let [paths (filterv #(not= (get-path before % ::absent)
                                                  (get-path after % ::absent))
                                    paths)]
                        {:proposal {:sub id
                                    :scope (:scope sub)
                                    :change-id change-id
                                    :delta delta
                                    :actor actor
                                    :tree @tree
                                    :paths paths
                                    :removed
                                      (filterv #(= ::absent
                                                   (get-path after % ::absent))
                                        paths)
                                    :before before
                                    :after after}}))))))))

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           data {:posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}
           down (atom false)
           src (fn [] (if @down (throw (ex-info "database down" {})) data))
           [r0 _] (subscribe
                    (registry {:replica (rep "server")
                               :source src
                               :on-unavailable (fn [_ _] nil)})
                    :all
                    {:pattern '{:posts ?all} :mode :replica :data data})
           _ (reset! down true)
           [_ m1] (subscribe r0
                             :one
                             {:pattern '{:posts {1 ?p}}
                              :mode :replica
                              :data data
                              :retry true})]
       (mapv (juxt :type :sub) (filter #(= :one (:sub %)) m1)))
     [[:error :one]])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           src {:name :blog
                :posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}
           sub (fn [reg id pat]
                 (subscribe reg id {:pattern pat :mode :replica :data src}))
           hold (fn [id msgs]
                  (evaluation/plain identity
                                    (replica-data
                                      (reduce receive
                                        (client {:replica (rep "c")})
                                        (filter #(= id (:sub %)) msgs))
                                      id)))
           [r0 m0] (sub (registry {:replica (rep "server") :source src})
                        :one
                        '{:name ?n :posts {1 ?p}})
           [_ m1] (sub r0 :all '{:posts ?all})
           ms (concat m0 m1)]
       {:only-own (every?
                    (fn [[p c]]
                      (or (:deleted c) (= [:name] p) (= [:posts 1] (take 2 p))))
                    (mapcat :delta (filter #(= :one (:sub %)) ms)))
        :one (hold :one ms)
        :all (hold :all ms)})
     {:only-own true
      :one {:name :blog :posts {1 {:id 2 :title :B}}}
      :all {:posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           db (atom {:board {:name :b
                             :cards [{:id 1 :title :A} {:id 2 :title :B}]}})
           src (fn [] @db)
           sub (fn [reg id pat]
                 (subscribe reg id {:pattern pat :mode :replica :data src}))
           only (fn [id read msgs]
                  (every? (fn [[p c]]
                            (or (:deleted c) (= read (take (count read) p))))
                          (mapcat :delta (filter #(= id (:sub %)) msgs))))
           hold (fn [id msgs]
                  (evaluation/plain identity
                                    (replica-data
                                      (reduce receive
                                        (client {:replica (rep "c")})
                                        (filter #(= id (:sub %)) msgs))
                                      id)))
           [r0 m0] (sub (registry {:replica (rep "server") :source src})
                        :one
                        '{:board {:cards {0 ?c}}})
           [_ m1] (sub r0 :all '{:board ?b})
           ms (concat m0 m1)]
       {:only-item (only :one [:board :cards 0] ms)
        :one (hold :one ms)
        :all (hold :all ms)})
     {:only-item true
      :one {:board {:cards {0 {:id 1 :title :A}}}}
      :all {:board {:name :b :cards [{:id 1 :title :A} {:id 2 :title :B}]}}})
  ;=> true
)

(defn handle
  "Apply a message from a client. Returns `[registry messages]`.

   Client messages:
   - `{:type :subscribe :sub id :pattern p :mode m? :scope s? :version v? :retry r?}` — needs
     `:data`, the subscriber's own data tree (or a no-arg fn returning it)
   - `{:type :unsubscribe :sub id}`
   - `{:type :resync :sub id}`

   A malformed message (see `refusal`) leaves the registry unchanged and is
   answered with a `:bad-message` error, whose `:sub` is nil when the
   message is not a map.

   A `:change` needs an accept step: use `propose` / `commit` / `reject`, or
   `sg.flybot.lasagna.sync.server`, which does that for you."
  ([reg msg] (handle reg msg {}))
  ([reg msg {:keys [data]}]
   (if-let [answer (refusal msg :error)]
     [reg [answer]]
     (let [{:keys [type sub pattern mode scope version retry]} msg]
       (case type
         :subscribe (subscribe reg
                               sub
                               {:pattern pattern
                                :data data
                                :mode mode
                                :scope scope
                                :version version
                                :retry retry})
         :unsubscribe [(unsubscribe reg sub) []]
         :resync (resync reg sub)
         [reg
          [(error-msg sub
                      (:error (sg.flybot.lasagna.sync.evaluation/error
                                :unknown-message
                                (str "Unknown message type "
                                     (pr-str type)))))]])))))

^:rct/test
(comment
  (= (message-problem '()) "a message is a map")
  ;=> true
  (= (message-problem '(1 2 3)) "a message is a map")
  ;=> true
  (= (message-problem (range 101)) "a message is a map")
  ;=> true
)
