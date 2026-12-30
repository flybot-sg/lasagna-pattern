(ns sg.flybot.lasagna.sync.proposal
  "Whether a change from the client of a `:replica` subscription may be proposed to the accept function, and what the proposal then says. It knows no `Replica`: it is given a registry, and the change with the canonical data before and after it, and answers `{:proposal p}` or `{:error e}`. It reads the subscriber's tree and the source, each at most once, and changes nothing. Whether the delta itself is valid, merging it, and committing or rejecting the proposal is for its callers."
  (:require sg.flybot.lasagna.sync.subscription
            sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.visibility))

(defn unfit
  "Why subscription `sub`, known as `id`, takes no changes, as
   `[type message]`; nil when it does."
  {:examples {[nil :s1] [:unknown-subscription "No subscription :s1"]
              [{:mode :view} :s1]
                [:not-replica "Subscription :s1 is not a :replica subscription"]
              [{:mode :replica} :s1] nil}}
  [sub id]
  (cond (nil? sub) [:unknown-subscription (str "No subscription " (pr-str id))]
        (not (sg.flybot.lasagna.sync.subscription/replica? sub))
          [:not-replica
           (str "Subscription " (pr-str id) " is not a :replica subscription")]
        :else nil))

(defn within-reads?
  "Whether each of `paths` is at or below one of `reads`, in the data
   `before` or `after` the change."
  {:examples {[[[:posts]] [[:posts 1 :title]] {:posts {1 {:title "a"}}}
               {:posts {1 {:title "b"}}}]
                true
              [[[:posts]] [[:users 1 :name]] {:users {1 {:name "a"}}}
               {:users {1 {:name "b"}}}]
                false
              [[[:posts]] [] {} {}] true}}
  [reads paths before after]
  (every? (fn [p]
            (some #(sg.flybot.lasagna.sync.path/covers? % p before after)
                  reads))
          paths))

(defn altered
  "Those of `paths` whose value differs between `before` and `after`."
  {:examples {[{:a 1 :b 2} {:a 1 :b 3} [[:a] [:b]]] [[:b]]
              [{:a 1} {} [[:a]]] [[:a]]
              [{:a 1} {:a 1} [[:a]]] []}}
  [before after paths]
  (filterv #(not= (sg.flybot.lasagna.sync.path/get-path
                    before
                    %
                    :sg.flybot.lasagna.sync/absent)
                  (sg.flybot.lasagna.sync.path/get-path
                    after
                    %
                    :sg.flybot.lasagna.sync/absent))
    paths))

(defn removed
  "Those of `paths` at which `after` has nothing."
  {:examples {[{:a 1} [[:a] [:b]]] [[:b]] [{:a nil} [[:a]]] [] [{} []] []}}
  [after paths]
  (filterv #(= :sg.flybot.lasagna.sync/absent
               (sg.flybot.lasagna.sync.path/get-path
                 after
                 %
                 :sg.flybot.lasagna.sync/absent))
    paths))

(defn settled
  "The proposal for `change`, which was found to be allowed: with the
   subscriber's `tree`, only the `:paths` it alters, and those of them it
   removes."
  {:examples
     {[{:paths [[:a] [:b]] :before {:a 1 :b 2} :after {:a 1}} :tree]
        {:paths [[:b]]
         :removed [[:b]]
         :before {:a 1 :b 2}
         :after {:a 1}
         :tree :tree}
      [{:paths [[:a]] :before {:a 1} :after {:a 1}} :tree]
        {:paths [] :removed [] :before {:a 1} :after {:a 1} :tree :tree}}}
  [{:keys [paths before after] :as change} tree]
  (let [paths (altered before after paths)]
    (assoc change
      :tree tree
      :paths paths
      :removed (removed after paths))))

(defn permitted
  "Read the tree of subscription `sub`, known as `id`, and the source, and
   check that they let it change `paths`, `after` being the data after the
   change. Returns `{:tree tree}` or `{:error e}`. One that cannot be read
   now makes the change `:unavailable`, not `:forbidden`; the source is not
   read when the tree cannot be."
  [opts sub id after paths]
  (let [context {:sub id}
        tree (sg.flybot.lasagna.sync.evaluation/attempt
               opts
               context
               #(sg.flybot.lasagna.sync.visibility/scoped sub))]
    (if (sg.flybot.lasagna.sync.evaluation/unavailable? tree)
      {:error (second tree)}
      (let [source (sg.flybot.lasagna.sync.evaluation/attempt
                     opts
                     context
                     #(sg.flybot.lasagna.sync.evaluation/from-tree
                        (fn []
                          (sg.flybot.lasagna.sync.evaluation/data-of
                            (:source opts)))))]
        (if (sg.flybot.lasagna.sync.evaluation/unavailable? source)
          {:error (second source)}
          (let [allowed
                  (sg.flybot.lasagna.sync.evaluation/attempt
                    opts
                    context
                    #(every?
                       (partial
                         sg.flybot.lasagna.sync.visibility/write-allowed?
                         (sg.flybot.lasagna.sync.visibility/tree-shown opts
                                                                       tree)
                         (sg.flybot.lasagna.sync.visibility/tree-shown opts
                                                                       source)
                         after)
                       paths))]
            (cond
              (sg.flybot.lasagna.sync.evaluation/unavailable? allowed)
                {:error (second allowed)}
              allowed {:tree tree}
              :else
                (sg.flybot.lasagna.sync.evaluation/error
                  :forbidden
                  "Change to what the subscriber's tree does not show as it is"))))))))

(defn proposed
  "`{:proposal p}` for `change`, or `{:error e}` when its subscription may
   not make it, or that cannot be told now. `change` is the proposal as far
   as the delta says it: `:sub`, `:scope`, `:change-id`, `:delta`, `:actor`,
   the canonical data `:before` and `:after`, and as `:paths` all that the
   delta touches."
  [reg {:keys [paths before after] id :sub :as change}]
  (let [sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
    (cond (not (within-reads? (:reads sub) paths before after))
            (sg.flybot.lasagna.sync.evaluation/error
              :forbidden
              "Change outside the subscription's read-set")
          ;; `before` is the canonical state, behind where the source could not
          ;; be read: `:paths` could come out empty, and the change be acked
          ;; without being saved
          (sg.flybot.lasagna.sync.subscription/behind? reg sub)
            (sg.flybot.lasagna.sync.evaluation/error
              :unavailable
              sg.flybot.lasagna.sync.subscription/behind-message)
          :else (let [answer (permitted (:sg.flybot.lasagna.sync/opts reg)
                                        sub
                                        id
                                        after
                                        paths)]
                  (if (contains? answer :error)
                    answer
                    {:proposal (settled change (:tree answer))})))))
