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
   - `registry` and friends     — server side of `:view` subscriptions; pure,
                                  every call returns `[registry messages]`
   - `client` / `receive`       — client side of `:view` subscriptions; pure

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
      (let [[sub msg] (refresh opts {:pattern pattern :data data :matcher matcher :version 0} id {})]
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
   - `:origin` — id of the change that caused this, copied into every push so
                 the client that made it can recognise its own change.

   Every subscription is re-run for now; using the changed paths to skip
   unaffected ones comes with read-sets."
  ([reg]
   (notify reg {}))
  ([reg {:keys [origin]}]
   (let [opts (::opts reg)]
     (reduce-kv (fn [[reg msgs] id sub]
                  (let [[sub msg] (refresh opts sub id {:origin origin})]
                    [(assoc-in reg [::subs id] sub) (cond-> msgs msg (conj msg))]))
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
  )
