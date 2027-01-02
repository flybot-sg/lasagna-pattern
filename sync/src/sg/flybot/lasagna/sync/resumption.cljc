(ns sg.flybot.lasagna.sync.resumption
  "How a client that reconnects with the version it holds takes its subscription up again without a snapshot: whether it can, which pushes it missed, what it is sent, and the recording of pushes that makes this possible. It knows no `History`, `Replica` or `ViewDelta`: it is given `since`, `record`, `digest` and `difference`, functions that do what is needed of them, and a registry, and answers messages or `[registry messages]`. What is done when a client cannot resume is for its callers."
  (:require sg.flybot.lasagna.sync.subscription
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.result))

(defn recorded
  "Record every `:push` in `msgs` in its subscription's history, where it has
   one. `record` is a fn of `[history push]` answering the next history."
  {:examples {[conj
               [{:sg.flybot.lasagna.sync/subs {:s {:history []}}}
                [{:type :push :sub :s :version 2} {:type :error :sub :s}]]]
                [{:sg.flybot.lasagna.sync/subs
                    {:s {:history [{:type :push :sub :s :version 2}]}}}
                 [{:type :push :sub :s :version 2} {:type :error :sub :s}]]
              [conj
               [{:sg.flybot.lasagna.sync/subs {:s {}}}
                [{:type :push :sub :s :version 2}]]]
                [{:sg.flybot.lasagna.sync/subs {:s {}}}
                 [{:type :push :sub :s :version 2}]]}}
  [record [reg msgs]]
  [(reduce
     (fn [reg {:keys [type sub] :as msg}]
       (if (and (= :push type)
                (get-in reg [:sg.flybot.lasagna.sync/subs sub :history]))
         (update-in reg [:sg.flybot.lasagna.sync/subs sub :history] record msg)
         reg))
     reg
     msgs) msgs])

(defn- gave-version?
  "Whether subscription `sub` has given its client a version. A `:view` one
   whose pattern has answered only errors so far has not: it holds an `:error`
   and no `:result`, and its `:version` is only the number that its first one
   will follow. A `:replica` one holds neither; where it was sent nothing,
   `:missed?` says so."
  {:examples {[{:version 6 :error {:type :match-failure}}] false
              [{:version 7 :result {'b 3}}] true
              [{:version 7 :result {'b 3} :error {:type :match-failure}}] true
              [{:version 7 :result nil :error {:type :match-failure}}] true
              [{:mode :replica :version 7}] true}}
  [sub]
  (or (contains? sub :result) (not (contains? sub :error))))

(defn resumable?
  "Whether existing subscription `sub`, nil when there is none, is the one the
   client asks to take up again: it names a version, asks for the same
   pattern, mode and scope, and no message to it was left out. Never one that
   has given no version yet (see `gave-version?`): the version the client
   names is then from an earlier subscription."
  {:examples
     {[{:pattern '{:a ?a} :version 2} {:pattern '{:a ?a} :version 1}] true
      [{:pattern '{:a ?a} :version 2}
       {:pattern '{:a ?a} :mode :view :scope [] :version 1}]
        true
      [{:pattern '{:a ?a} :version 2} {:pattern '{:a ?a}}] false
      [{:pattern '{:a ?a} :version 2} {:pattern '{:a ?b} :version 2}] false
      [{:pattern '{:a ?a} :version 2 :missed? true}
       {:pattern '{:a ?a} :version 2}]
        false
      [nil {:pattern '{:a ?a} :version 1}] false}}
  [sub {:keys [pattern mode scope version]}]
  (boolean (and sub
                (some? version)
                (not (:missed? sub))
                (gave-version? sub)
                (= pattern (:pattern sub))
                (= (or mode :view) (or (:mode sub) :view))
                (= (vec scope) (vec (:scope sub))))))

(defn missed-pushes
  "The pushes that bring a client holding `version` to the version of `sub`,
   oldest first, empty when it is up to date; nil when they are not known.
   `since` is a fn of `[history version]` answering the pushes after it."
  {:examples {[(fn [h _] h) {:version 2} 2] []
              [(fn [h _] h) {:version 2} 1] nil
              [(fn [h _] h) {:version 2 :history [{:base 1 :version 2}]} 1]
                [{:base 1 :version 2}]
              [(fn [h _] h) {:version 3 :history [{:base 1 :version 2}]} 1] nil
              [(fn [_ _] nil) {:version 3 :history [{:base 1 :version 2}]} 0]
                nil}}
  [since sub version]
  (let [missed (cond (= version (:version sub)) []
                     (:history sub) (since (:history sub) version))]
    (when (and missed
               (or (empty? missed) (= (:version sub) (:version (peek missed)))))
      missed)))

(defn resume
  "Messages that bring a client holding `:version` of existing subscription
   `id` up to date without a snapshot: the pushes it missed, then
   `:resumed`. Nil when that is not possible.

   The missed pushes were cut down to the subscriber's tree at the time,
   which may since have changed (`:data` of `asked` is the new one). For a
   `:replica` subscription, `:resumed` carries the digest of the data a
   snapshot would give now, which `digest`, a fn of the subscription,
   answers; a client whose data differs asks for a `:resync`, which drops
   what it may no longer see."
  [since digest reg id asked]
  (let [sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
    (when (resumable? sub asked)
      (when-let [missed (missed-pushes since sub (:version asked))]
        ;; a digest of a tree that cannot be read now: no resume, and the
        ;; subscribe that follows tells the client it is unavailable
        (let [replica? (sg.flybot.lasagna.sync.subscription/replica? sub)
              d (when replica?
                  (sg.flybot.lasagna.sync.evaluation/attempt
                    (:sg.flybot.lasagna.sync/opts reg)
                    {:sub id}
                    #(digest (assoc sub :data (:data asked)))))]
          (when-not (sg.flybot.lasagna.sync.evaluation/unavailable? d)
            (conj missed
                  (cond-> {:type :resumed :sub id :version (:version sub)}
                    replica? (assoc :digest d)))))))))

(defn- taken-up
  "Subscription `sub` as it is when its client asks for it again with `asked`:
   on the new tree, no longer detached, and with no error counted as told, so
   that the client is told the one its pattern gives now though it is the same
   again. The last result and its version are kept."
  {:examples
     {[{:version 7 :result {'n 1} :data {:n 1} :error {:type :unavailable}}
       {:data {:n 2} :retry true}]
        {:version 7 :result {'n 1} :data {:n 2} :retry? true}
      [{:version 7 :result nil :data {:n 1} :error {:type :match-failure}}
       {:data {:n 1}}]
        {:version 7 :result nil :data {:n 1} :retry? false}
      [{:version 7 :result {'n 1} :data {:n 1} :retry? true :detached-at 5}
       {:data {:n 1}}]
        {:version 7 :result {'n 1} :data {:n 1} :retry? false}
      [{:mode :replica :version 1 :data {:a 1} :detached-at 5}
       {:data {:a 2} :retry true}]
        {:mode :replica :version 1 :data {:a 2} :retry? true}}}
  [sub {:keys [data retry]}]
  (-> sub
      (assoc :data data
             :retry? (boolean retry))
      (dissoc :detached-at :error)))

(defn resubscribed
  "Existing subscription `id` taken up again by a client that `msgs` bring up
   to date (see `resume`). A `:view` subscription follows its new tree at
   once: `difference` is what `sync.result` is given, `record` as for
   `recorded`. Where its pattern gives an error now, that `:error` comes after
   `:resumed`, also when the client was told the same before. Where it was in
   an error and its pattern gives a result now, a `:push` before `:resumed`
   tells the client so, also when the result equals the last one sent."
  {:examples {[nil nil
               {:sg.flybot.lasagna.sync/subs
                  {:s {:mode :replica :version 1 :data {:a 1} :detached-at 5}}}
               :s {:data {:a 2} :retry true}
               [{:type :resumed :sub :s :version 1 :digest "d"}]]
                [{:sg.flybot.lasagna.sync/subs
                    {:s {:mode :replica :version 1 :data {:a 2} :retry? true}}}
                 [{:type :resumed :sub :s :version 1 :digest "d"}]]
              [nil nil
               {:sg.flybot.lasagna.sync/subs
                  {:s {:mode :replica :version 1 :data {:a 1} :retry? true}}} :s
               {:data {:a 1}} [{:type :resumed :sub :s :version 1 :digest "d"}]]
                [{:sg.flybot.lasagna.sync/subs
                    {:s {:mode :replica :version 1 :data {:a 1} :retry? false}}}
                 [{:type :resumed :sub :s :version 1 :digest "d"}]]}}
  [difference record reg id asked msgs]
  (let [path [:sg.flybot.lasagna.sync/subs id]
        held (get-in reg path)
        sub (taken-up held asked)]
    (if (sg.flybot.lasagna.sync.subscription/replica? sub)
      [(assoc-in reg path sub) msgs]
      (let [;; a nil error: the client is in one, but none counts as told, so
            ;; its end is told, and so is the same error again
            sub (cond-> sub (contains? held :error) (assoc :error nil))
            [reg msg] (sg.flybot.lasagna.sync.result/followed
                        difference
                        (assoc-in reg path sub)
                        id
                        {})
            version (get-in reg (conj path :version))]
        ;; only the new push: the missed ones are in the history already
        [(first (recorded record [reg [msg]]))
         (sg.flybot.lasagna.sync.result/resumed-messages msgs version msg)]))))
