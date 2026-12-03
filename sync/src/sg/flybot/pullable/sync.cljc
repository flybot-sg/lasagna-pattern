(ns sg.flybot.pullable.sync
  "Keep the result of a pattern up to date somewhere else as the underlying
   data changes.

   Built on `sg.flybot.pullable` and following its design: data in, data out,
   no I/O. Sync never changes the user's source data; the user owns mutations
   and storage and tells sync when something changed.

   ## Pieces

   - `run`                      — run a pattern, result as plain data
   - `ViewDelta`                — diff/patch/combine results; `replace-delta`
                                  is the default, editscript is in
                                  `sg.flybot.pullable.sync.editscript`
   - `reads` / `affected?`      — what a pattern depends on, and whether a
                                  change can affect it
   - `registry` and friends     — server side of `:view` subscriptions; pure,
                                  every call returns `[registry messages]`;
                                  `handle` applies a client message
   - `Replica`                  — mergeable entity state; LWW default in
                                  `sg.flybot.pullable.sync.lww`
   - `client` / `receive`       — client side of `:view` subscriptions; pure.
                                  `sg.flybot.pullable.sync.connection` wraps it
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
  (:require
   [clojure.walk :as walk]
   [sg.flybot.pullable.impl :as impl]
   [sg.flybot.pullable.sandbox :as sandbox]))

;;=============================================================================
;; Errors
;;=============================================================================

(defn- error
  "Error as data, shaped like `collection` errors."
  ([type message]
   (error type message nil))
  ([type message path]
   {:error (cond-> {:type type :message message}
             (some? path) (assoc :path path))}))

(defn- ex-message* [e]
  #?(:clj (or (ex-message e) (str (class e)))
     :cljs (or (ex-message e) (str e))))

;;=============================================================================
;; Running patterns
;;=============================================================================

(def ^:private compile-opt-keys
  [:schema :resolve :eval-fn :rules :only])

(defn- compile*
  "Compile `pattern`, sandboxed unless `opts` give their own `:resolve` /
   `:eval-fn`. Returns `{:matcher f}` or an error map. Most invalid patterns
   do not throw here: pattern compiles them to a matcher that always fails
   with matcher type `:schema`, which `evaluate` reports as
   `:invalid-pattern`."
  [pattern opts]
  (try
    (sandbox/check-depth! pattern)
    {:matcher (impl/compile-pattern pattern (merge sandbox/opts (select-keys opts compile-opt-keys)))}
    (catch #?(:clj Exception :cljs :default) e
      (error :invalid-pattern (ex-message* e)))))

(defn- plain
  "Turn a result into plain data so it can be diffed and sent: `realize` is
   applied to every node first, then seqs (lazy or not) become vectors."
  [realize x]
  (walk/prewalk (fn [node]
                  (let [node (realize node)]
                    (if (seq? node) (vec node) node)))
                x))

(defn- data-of
  "A subscriber's data is either the data itself or a no-arg function
   returning it, called on every evaluation."
  [data]
  (if (fn? data) (data) data))

(defn- evaluate
  "Run a compiled matcher. Returns `{:result vars}` or an error map."
  [matcher data {:keys [realize] :or {realize identity}}]
  (try
    (let [r (matcher (impl/vmr (data-of data)))]
      (cond
        ;; only compile errors produce :schema failures
        (and (impl/failure? r) (= :schema (:matcher-type r)))
        (error :invalid-pattern (:reason r))

        (impl/failure? r)
        (error :match-failure (:reason r) (:path r))

        :else
        {:result (plain realize (:vars r))}))
    (catch #?(:clj Exception :cljs :default) e
      (error :exception (ex-message* e)))))

(defn run
  "Run `pattern` against `data` and return its variable bindings as plain
   data: `{:result {'x ...}}`, or `{:error {:type :message :path?}}`.

   `data` can be a no-arg function returning the data.

   Options:
   - `:realize` — fn applied to every node of the result before diffing,
                  e.g. to turn a bound collection into wire data
                  (default `identity`). Seqs always become vectors.
   - `:schema`, `:rules`, `:only` — passed to the pattern compiler.
   - `:resolve`, `:eval-fn` — symbol resolution for `:when` predicates.
     Patterns are sandboxed by default, as in `remote`: only the
     predicates in `sg.flybot.pullable.sandbox/safe-predicates`, no code
     evaluation, and a nesting limit. Pass your own (e.g.
     `sandbox/resolver`) to allow more for trusted patterns."
  ([pattern data]
   (run pattern data {}))
  ([pattern data opts]
   (let [{:keys [matcher] :as compiled} (compile* pattern opts)]
     (if matcher
       (evaluate matcher data opts)
       compiled))))

^:rct/test
(comment
  (run '{:a ?a} {:a 1 :b 2}) ;=> {:result '{a 1}}

  ;; seqs become vectors so results diff positionally
  (run '{:xs [?first ?rest*]} {:xs '(1 2 3)}) ;=> {:result '{first 1 rest [2 3]}}

  ;; data can be a function, called on every run
  (run '{:a ?a} (fn [] {:a 42})) ;=> {:result '{a 42}}

  ;; :realize transforms nodes before they are made plain
  (run '{:a ?a} {:a 1} {:realize #(if (number? %) (* 10 %) %)}) ;=> {:result '{a 10}}

  ;; patterns are sandboxed: whitelisted predicates only
  (run '{:a (?a :when even?)} {:a 2}) ;=> {:result '{a 2}}
  (-> (run '{:a (?a :when slurp)} {:a "/etc/passwd"}) :error :type) ;=> :invalid-pattern
  (-> (run (reduce (fn [p _] {:a p}) '?x (range 101)) {}) :error :message) ;=> "Pattern too deeply nested"

  ;; failures are data
  (-> (run '{:a {:b ?b}} {:a 1}) :error :type) ;=> :match-failure
  (-> (run '{:a (? :nope)} {}) :error :type) ;=> :invalid-pattern
  (-> (run '{:a ?a} (fn [] (throw (ex-info "boom" {})))) :error) ;=> {:type :exception :message "boom"}
  )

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

   Takes the `:rules` / `:only` options of `run`. A pattern that cannot be
   analysed reads everything: `#{[]}`."
  ([pattern]
   (reads pattern {}))
  ([pattern opts]
   (try
     (set (form-reads (rewrite pattern opts) []))
     (catch #?(:clj Exception :cljs :default) _
       #{[]}))))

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

(defn- paths-overlap?
  "One path is a prefix of the other, segment by segment."
  [p q]
  (every? true? (map segments-overlap? p q)))

(defn affected?
  "Can a change at any of `changes` affect a pattern with read-set `rs`?

   `changes` is a collection of paths into the data, written like the
   pattern's keys, e.g. `[[:posts {:post/id 1}]]`. A change at a path
   covers everything under it, and `?_` matches any one segment, e.g.
   `[?_ :posts {:post/id 1}]` for a collection that appears under every role.

   nil `changes` means unknown, so every pattern is affected."
  [rs changes]
  (if (nil? changes)
    true
    (boolean (some (fn [r] (some #(paths-overlap? r %) changes)) rs))))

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

(defn diff
  "Delta turning `old` into `new` with `ViewDelta` `d`, or nil when they are
   equal."
  [d old new]
  (when (not= old new)
    (-diff d old new)))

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
   `sg.flybot.pullable.sync.lww/replica`."
  (empty-state [r]
    "Initial state.")
  (merge-delta [r state delta]
    "State after merging `delta`. Must be idempotent, commutative and
     associative, so duplicates and reordering are harmless.")
  (local-delta [r state after]
    "Delta for a local edit: the user turned `(as-data r state)` into
     `after`, however they liked.")
  (as-data [r state]
    "Data that patterns run against. Plain data, or a map whose parts are
     computed when read.")
  (delta-paths [r delta]
    "Paths in `as-data` that `delta` touches.")
  (restrict [r delta tree]
    "The part of `delta` that `tree`, one subscriber's own data tree, shows.
     Whatever the tree hides never reaches that subscriber."))

;;=============================================================================
;; Server: subscription registry (:view mode)
;;=============================================================================

(defn registry
  "An empty subscription registry. A plain value; every operation returns
   `[registry messages]` and sending the messages is the caller's job.

   Options (apply to every subscription):
   - `:delta` — `ViewDelta` implementation (default `replace-delta`)
   - the options of `run`"
  ([]
   (registry {}))
  ([opts]
   {::opts (merge {:delta replace-delta} opts)
    ::subs {}}))

(defn subscriptions
  "Ids of the registry's subscriptions."
  [reg]
  (set (keys (::subs reg))))

(defn- snapshot-msg [id {:keys [version result]}]
  {:type :snapshot :sub id :version version :result result})

(defn- error-msg [id err]
  {:type :error :sub id :error err})

(defn- refresh
  "Re-run a subscription. Returns `[sub message-or-nil]`.

   - error, same as last time           -> no message
   - error                              -> :error, last result kept
   - no result sent yet, or `snapshot?` -> :snapshot
   - result unchanged                   -> no message
   - result changed                     -> :push with a delta from the last
                                           sent result"
  [opts sub id {:keys [snapshot? origin]}]
  (let [{:keys [result error]} (evaluate (:matcher sub) (:data sub) opts)]
    (cond
      error
      (if (= error (:error sub))
        [sub nil]
        [(assoc sub :error error) (error-msg id error)])

      (or snapshot? (not (contains? sub :result)))
      (let [sub (-> sub (dissoc :error) (assoc :result result) (update :version inc))]
        [sub (snapshot-msg id sub)])

      :else
      (let [sub   (dissoc sub :error)
            delta (diff (:delta opts) (:result sub) result)]
        (if (nil? delta)
          [sub nil]
          (let [base (:version sub)
                sub  (assoc sub :result result :version (inc base))]
            [sub (cond-> {:type :push :sub id :base base :version (:version sub) :delta delta}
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

   An existing subscription with the same id is replaced."
  [reg id {:keys [pattern data]}]
  (let [opts (::opts reg)
        {:keys [matcher] :as compiled} (compile* pattern opts)]
    (if-not matcher
      [(update reg ::subs dissoc id) [(error-msg id (:error compiled))]]
      (let [sub       {:pattern pattern :data data :matcher matcher :version 0
                       :reads (reads pattern opts)}
            [sub msg] (refresh opts sub id {})]
        (if (= :invalid-pattern (get-in sub [:error :type]))
          [(update reg ::subs dissoc id) [msg]]
          [(assoc-in reg [::subs id] sub) [msg]])))))

(defn unsubscribe
  "Remove subscription `id`. Returns the registry."
  [reg id]
  (update reg ::subs dissoc id))

(defn notify
  "Tell sync that data may have changed. Re-runs the subscriptions and returns
   `[registry messages]`: a `:push` for each changed result, plus `:snapshot`
   or `:error` messages where those apply.

   Options:
   - `:changes` — paths that changed, as for `affected?`. Only subscriptions
                  whose read-set they can affect are re-run. Omitted or nil
                  means unknown: every subscription is re-run.
   - `:origin`  — id of the change that caused this, copied into every push
                  so the client that made it can recognise its own change."
  ([reg]
   (notify reg {}))
  ([reg {:keys [changes origin]}]
   (let [opts (::opts reg)]
     (reduce-kv (fn [[reg msgs] id sub]
                  (if-not (affected? (:reads sub) changes)
                    [reg msgs]
                    (let [[sub msg] (refresh opts sub id {:origin origin})]
                      [(assoc-in reg [::subs id] sub) (cond-> msgs msg (conj msg))])))
                [reg []]
                (::subs reg)))))

(defn resync
  "Send subscription `id` a fresh snapshot, e.g. after the client reports a
   version mismatch. Returns `[registry messages]`."
  [reg id]
  (if-let [sub (get-in reg [::subs id])]
    (let [[sub msg] (refresh (::opts reg) sub id {:snapshot? true})]
      [(assoc-in reg [::subs id] sub) [msg]])
    [reg [(error-msg id (:error (error :unknown-subscription (str "No subscription " (pr-str id)))))]]))

(defn handle
  "Apply a message from a client. Returns `[registry messages]`.

   Client messages:
   - `{:type :subscribe :sub id :pattern p}` — needs `:data`, the
     subscriber's own data tree (or a no-arg fn returning it)
   - `{:type :unsubscribe :sub id}`
   - `{:type :resync :sub id}`"
  ([reg msg]
   (handle reg msg {}))
  ([reg {:keys [type sub pattern]} {:keys [data]}]
   (case type
     :subscribe   (subscribe reg sub {:pattern pattern :data data})
     :unsubscribe [(unsubscribe reg sub) []]
     :resync      (resync reg sub)
     [reg [(error-msg sub (:error (error :unknown-message (str "Unknown message type " (pr-str type)))))]])))

;;=============================================================================
;; Client (:view mode)
;;=============================================================================

(defn client
  "An empty client: the views of its subscriptions. A plain value, updated
   with `receive`.

   Options:
   - `:delta` — `ViewDelta` implementation, the same as the server's
                (default `replace-delta`)"
  ([]
   (client {}))
  ([{:keys [delta] :or {delta replace-delta}}]
   {::delta delta
    ::views {}}))

(defn view
  "The client's view of subscription `id`: `{:version :result}`, plus
   `:error` when the last message was an error and `:stale? true` when a
   push did not match the version held and a `resync` is needed."
  [c id]
  (get-in c [::views id]))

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
   the view is marked stale and keeps its last result."
  [c {:keys [type sub] :as msg}]
  (case type
    :snapshot
    (assoc-in c [::views sub] (select-keys msg [:version :result]))

    :push
    (let [{:keys [version result stale?]} (view c sub)]
      (if (and (some? version) (not stale?) (= version (:base msg)))
        (assoc-in c [::views sub] {:version (:version msg)
                                   :result  (patch (::delta c) result (:delta msg))})
        (assoc-in c [::views sub :stale?] true)))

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
  )
