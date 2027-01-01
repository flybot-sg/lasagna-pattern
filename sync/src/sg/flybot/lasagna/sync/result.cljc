(ns sg.flybot.lasagna.sync.result
  "How the `:view` subscriptions of a registry follow their data: a pattern is run again on the subscriber's own tree, and its client is told of the result by a snapshot, a push of the difference, or an error, or nothing when it is as before. It knows no `ViewDelta`: it is given `difference`, a fn of `[old new]` answering the delta between two results, nil when they are equal, and a registry, and answers `[registry messages]`, or one message or nil where it follows one subscription. Recording pushes in a history, whether a client can resume, and `:replica` subscriptions are for its callers."
  (:require sg.flybot.lasagna.sync.message
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.subscription))

(defn pushed
  "The subscription `sub` with the new `result`, and the `:push` that brings
   its client there from the last one sent: `[sub message]`. The message is
   nil when the result is unchanged."
  {:examples
     {[vector {:result 1 :version 1} :s 2 nil]
        [{:result 2 :version 2}
         {:type :push :sub :s :base 1 :version 2 :delta [1 2]}]
      [vector {:result 1 :version 1} :s 2 :c1]
        [{:result 2 :version 2}
         {:type :push :sub :s :base 1 :version 2 :delta [1 2] :origin :c1}]
      [(constantly nil) {:result 1 :version 1} :s 1 :c1] [{:result 1 :version 1}
                                                          nil]}}
  [difference sub id result origin]
  (let [delta (difference (:result sub) result)]
    (if (nil? delta)
      [sub nil]
      (let [base (:version sub)
            sub (assoc sub
                  :result result
                  :version (inc base))]
        [sub
         (cond->
           {:type :push :sub id :base base :version (:version sub) :delta delta}
           (some? origin) (assoc :origin origin))]))))

(defn told
  "What the client of `sub` is told when its pattern now answers
   `{:result r}` or `{:error e}`. Returns `[sub message-or-nil]`.

   - error, same as last time           -> no message
   - error                              -> :error, last result kept
   - no result sent yet, or `snapshot?` -> :snapshot
   - result unchanged                   -> no message
   - result changed                     -> :push with a delta from the last
                                           sent result"
  {:examples
     {[vector {:version 0} :s {:result 1} {}]
        [{:version 1 :result 1} {:type :snapshot :sub :s :version 1 :result 1}]
      [vector {:version 1 :result 1} :s {:result 1} {:snapshot? true}]
        [{:version 2 :result 1} {:type :snapshot :sub :s :version 2 :result 1}]
      [vector {:version 1 :result 1 :error {:type :e}} :s {:error {:type :e}}
       {}]
        [{:version 1 :result 1 :error {:type :e}} nil]
      [vector {:version 1 :result 1 :error {:type :e}} :s {:result 2} {}]
        [{:version 2 :result 2}
         {:type :push :sub :s :base 1 :version 2 :delta [1 2]}]}}
  [difference sub id {:keys [result error]} {:keys [snapshot? origin]}]
  (cond error (if (= error (:error sub))
                [sub nil]
                [(assoc sub :error error)
                 (sg.flybot.lasagna.sync.message/error-msg id error)])
        (or snapshot? (not (contains? sub :result)))
          (let [sub (-> sub
                        (dissoc :error)
                        (assoc :result result)
                        (update :version inc))]
            [sub (sg.flybot.lasagna.sync.message/snapshot-msg id sub)])
        :else (pushed difference (dissoc sub :error) id result origin)))

(defn followed
  "Run the pattern of the registry's `:view` subscription `id` again. Returns
   `[registry message-or-nil]`, see `told`; `how` is
   `{:snapshot? :origin}`."
  [difference reg id how]
  (let [sub (get-in reg [:sg.flybot.lasagna.sync/subs id])
        answer (sg.flybot.lasagna.sync.evaluation/evaluate
                 (:matcher sub)
                 (:data sub)
                 (assoc (:sg.flybot.lasagna.sync/opts reg)
                   :sg.flybot.lasagna.sync/context {:sub id}))
        [sub msg] (told difference sub id answer how)]
    [(assoc-in reg [:sg.flybot.lasagna.sync/subs id] sub) msg]))

(defn subscribed
  "Add `:view` subscription `id`, whose pattern is compiled to `matcher`, and
   run it once. Returns `[registry messages]`. A pattern that turns out to be
   invalid when it runs is not added.

   `:start` is the integer that the versions of this subscription are counted
   from, 0 when it is missing: its first snapshot has the one after it. The
   caller chooses it so that the versions differ from those of other
   subscriptions, e.g. of an earlier one under the same id."
  [difference reg id {:keys [pattern data start] :or {start 0}} matcher]
  (let [opts (:sg.flybot.lasagna.sync/opts reg)
        sub (cond-> {:pattern pattern
                     :data data
                     :matcher matcher
                     :version start
                     :reads (sg.flybot.lasagna.sync.path/reads pattern opts)}
              (:history opts) (assoc :history (:history opts)))
        [added msg] (followed
                      difference
                      (assoc-in reg [:sg.flybot.lasagna.sync/subs id] sub)
                      id
                      {})]
    (if (= :invalid-pattern
           (get-in added [:sg.flybot.lasagna.sync/subs id :error :type]))
      [reg [msg]]
      [added [msg]])))

(defn notified
  "Run again every `:view` subscription that `changes` can affect. Returns
   `[registry messages]`; `origin` is copied into every push."
  [difference reg changes origin]
  (reduce-kv (fn [[reg msgs] id sub]
               (if (or (sg.flybot.lasagna.sync.subscription/replica? sub)
                       (not (sg.flybot.lasagna.sync.path/affected? (:reads sub)
                                                                   changes)))
                 [reg msgs]
                 (let [[reg msg] (followed difference reg id {:origin origin})]
                   [reg (cond-> msgs msg (conj msg))])))
             [reg []]
             (:sg.flybot.lasagna.sync/subs reg)))

(defn resumed-messages
  "The messages of a client that resumes, `msgs`, a vector ending in
   `:resumed`, with `msg`, what following its new tree gave: a push goes
   before `:resumed`, an error after it. `version` is the one the
   subscription then has."
  {:examples {[[{:type :resumed :sub :s :version 1}] 2
               {:type :push :sub :s :base 1 :version 2 :delta 0}]
                [{:type :push :sub :s :base 1 :version 2 :delta 0}
                 {:type :resumed :sub :s :version 2}]
              [[{:type :resumed :sub :s :version 1}] 1 {:type :error :sub :s}]
                [{:type :resumed :sub :s :version 1} {:type :error :sub :s}]
              [[{:type :resumed :sub :s :version 1}] 1 nil]
                [{:type :resumed :sub :s :version 1}]}}
  [msgs version msg]
  (let [done (assoc (peek msgs) :version version)]
    (case (:type msg)
      :push (conj (pop msgs) msg done)
      :error (conj (pop msgs) done msg)
      msgs)))
