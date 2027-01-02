(ns sg.flybot.lasagna.sync.lww-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.lww :as lww :refer [drift-check replica]]
            [sg.flybot.lasagna.sync.visibility :as visibility]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest hlc?-test
  (is
    (true?
      (let [v (#'lww/validate-delta
               {}
               {}
               60000
               (constantly 1000)
               {[:title]
                  {:value "a" :hlc [1000 9223372036854775806] :actor "x"}})]
        (boolean
          (and ((fn [v]
                  (and (= :invalid-delta (get-in v [:error :type]))
                       (string? (get-in v [:error :message]))
                       (pos? (count (get-in v [:error :message])))))
                 v)
               ((fn [v]
                  (and (map? v) (some? (:error v)) (not (contains? v :actor))))
                 v)
               ((fn [v] (some? (:error v))) v)))))))

(deftest path-problem-test
  (is (true? (let [v (#'lww/path-problem
                      {}
                      [:sg.flybot.lasagna.sync.lww/cell :deleted])]
               (boolean (and ((fn [v] (and (string? v) (pos? (count v))))
                               v))))))
  (is (true?
        (let [v (#'lww/path-problem
                 {[:posts] :post/id}
                 [:posts {:post/id 1} :title :sg.flybot.lasagna.sync.lww/cell])]
          (boolean (and ((fn [v] (and (string? v) (pos? (count v)))) v))))))
  (is (true? (let [v (#'lww/path-problem
                      {[:posts] :post/id}
                      [:settings :theme :colour :sg.flybot.lasagna.sync.lww/cell
                       :value])]
               (boolean (and ((fn [v] (and (string? v) (pos? (count v))))
                               v)))))))

(deftest replica-test
  (is (= {}
         (first (sync/restrict
                  (replica {:actor :server
                            :collections {[:posts] :post/id}
                            :types '{[:posts ?_ :likes] :counter}})
                  {[:posts {:post/id 1} :likes]
                     {:counter {:server {:p 5 :n 5}} :hlc [2 0] :actor :server}}
                  (visibility/shown-by {:posts {{:post/id 1} {:likes 5}}})
                  nil))))
  (is (= {}
         (first (sync/restrict
                  (replica {:actor :server
                            :collections {[:posts] :post/id}
                            :types '{[:posts ?_ :likes] :counter}})
                  {[:posts {:post/id 1} :likes] {:counter {:server {:p 42 :n 0}}
                                                 :hlc [1 0]
                                                 :actor :server}}
                  (visibility/shown-by {:posts {{:post/id 1} {:likes 0}}})
                  nil))))
  (is (= {}
         (first (sync/restrict
                  (replica {:actor :server
                            :collections {[:posts] :post/id}
                            :types '{[:posts ?_ :tags] :set}})
                  {[:posts {:post/id 1} :tags]
                     {:set {:secret {:add #{[[2 0] :x]}}} :hlc [2 0] :actor :x}}
                  (visibility/shown-by {:posts {{:post/id 1} {:tags
                                                                #{:public}}}})
                  nil)))))

(deftest drift-check-test
  (is (nil? ((drift-check {:max-drift 100 :now (constantly 1000)})
              {[:a] {:value 1 :hlc [1050 0] :actor "x"}})))
  (is (= {:type :clock-drift :message "Change stamped too far in the future"}
         ((drift-check {:max-drift 100 :now (constantly 1000)})
           {[:a] {:value 1 :hlc [2000 0] :actor "x"}})))
  (let [clock (atom 1000)
        r (fn r [actor] (replica {:actor actor :now #(deref clock)}))
        a (r "a")
        b (r "b")
        ;; a local edit becomes a delta of changed leaves
        d1 (sync/local-delta a
                             (sync/empty-state a)
                             {:posts {{:id 1} {:title "Hi" :tags [:x]}}})]
    (is (= #{[:posts {:id 1} :title] [:posts {:id 1} :tags]}
           (sync/delta-paths a d1)))
    (let [sa (sync/merge-delta a (sync/empty-state a) d1)]
      (is (= {:posts {{:id 1} {:title "Hi" :tags [:x]}}} (sync/as-data a sa)))
      ;; b receives it
      (let [sb (sync/merge-delta b (sync/empty-state b) d1)]
        (is (= (sync/as-data b sb) (sync/as-data a sa)))
        ;; concurrent edits to different attributes both survive
        (swap! clock inc)
        (let [da (sync/local-delta
                   a
                   sa
                   (assoc-in (sync/as-data a sa) [:posts {:id 1} :title] "A"))
              db (sync/local-delta
                   b
                   sb
                   (assoc-in (sync/as-data b sb) [:posts {:id 1} :tags] [:y]))
              sa2 (-> sa
                      (#(sync/merge-delta a % da))
                      (#(sync/merge-delta a % db)))
              sb2 (-> sb
                      (#(sync/merge-delta b % db))
                      (#(sync/merge-delta b % da)))]
          (is (= {:posts {{:id 1} {:title "A" :tags [:y]}}}
                 (sync/as-data a sa2)))
          (is (= (sync/as-data b sb2) (sync/as-data a sa2)))
          ;; concurrent edits to the same attribute: the higher [hlc actor] wins, everywhere
          (swap! clock inc)
          (let [da3 (sync/local-delta a
                                      sa2
                                      (assoc-in (sync/as-data a sa2)
                                        [:posts {:id 1} :title]
                                        "from a"))
                db3 (sync/local-delta b
                                      sb2
                                      (assoc-in (sync/as-data b sb2)
                                        [:posts {:id 1} :title]
                                        "from b"))]
            (is (= "from b"
                   (get-in
                     (sync/as-data
                       a
                       (sync/merge-delta a (sync/merge-delta a sa2 da3) db3))
                     [:posts {:id 1} :title])))
            (is (= "from b"
                   (get-in
                     (sync/as-data
                       b
                       (sync/merge-delta b (sync/merge-delta b sb2 db3) da3))
                     [:posts {:id 1} :title])))
            ;; merging is idempotent (the clock still moves on)
            (is (= (:cells (sync/merge-delta a (sync/merge-delta a sa2 da) da))
                   (:cells (sync/merge-delta a sa2 da))))
            ;; deletes are tombstones
            (swap! clock inc)
            (let [dd (sync/local-delta a sa2 {})]
              (is (true? (every? :deleted (vals dd))))
              (is (= {} (sync/as-data a (sync/merge-delta a sa2 dd))))
              ;; a later write below a value overrides it, in either merge order
              (let [above {[:a] {:value 5 :hlc [1 0] :actor "a"}}
                    below {[:a :b] {:value 1 :hlc [2 0] :actor "b"}}]
                (is (= {:a {:b 1}}
                       (sync/as-data a
                                     (-> (sync/empty-state a)
                                         (#(sync/merge-delta a % above))
                                         (#(sync/merge-delta a % below))))))
                (is (= {:a {:b 1}}
                       (sync/as-data a
                                     (-> (sync/empty-state a)
                                         (#(sync/merge-delta a % below))
                                         (#(sync/merge-delta a % above))))))
                ;; and a later write above a value overrides what is below
                (is (= {:a 7}
                       (sync/as-data
                         a
                         (-> (sync/empty-state a)
                             (#(sync/merge-delta a % below))
                             (#(sync/merge-delta
                                 a
                                 %
                                 {[:a] {:value 7 :hlc [3 0] :actor "a"}}))))))
                ;; deleting it removes everything there written earlier
                (is (= {}
                       (sync/as-data
                         a
                         (-> (sync/empty-state a)
                             (#(sync/merge-delta a % below))
                             (#(sync/merge-delta
                                 a
                                 %
                                 {[:a] {:value 7 :hlc [3 0] :actor "a"}}))
                             (#(sync/merge-delta a
                                                 %
                                                 {[:a] {:deleted true
                                                        :hlc [4 0]
                                                        :actor "a"}}))))))
                ;; a tombstone on a map removes the cells below it, in either merge
                ;; order, but not those written after it
                (let [gone {[:a] {:deleted true :hlc [3 0] :actor "a"}}
                      after-gone {[:a :c] {:value 2 :hlc [4 0] :actor "b"}}]
                  (is (= {}
                         (sync/as-data a
                                       (-> (sync/empty-state a)
                                           (#(sync/merge-delta a % below))
                                           (#(sync/merge-delta a % gone))))))
                  (is (= {}
                         (sync/as-data a
                                       (-> (sync/empty-state a)
                                           (#(sync/merge-delta a % gone))
                                           (#(sync/merge-delta a % below))))))
                  (is (= {:a {:c 2}}
                         (sync/as-data a
                                       (-> (sync/empty-state a)
                                           (#(sync/merge-delta a % below))
                                           (#(sync/merge-delta a % after-gone))
                                           (#(sync/merge-delta a % gone))))))
                  ;; removing the last attribute removes the emptied maps above it
                  (let [one (sync/merge-delta
                              a
                              (sync/empty-state a)
                              {[:x :y :z] {:value 1 :hlc [1 0] :actor "a"}})]
                    (is (= {}
                           (sync/as-data a
                                         (sync/merge-delta a
                                                           one
                                                           {[:x :y :z]
                                                              {:deleted true
                                                               :hlc [2 0]
                                                               :actor "a"}}))))
                    ;; the stored data always equals a rebuild from all cells
                    (let [rebuilt (fn rebuilt [st]
                                    (let [v (#'lww/rebuild (:cells st) [])]
                                      (if (= ::lww/none v) {} v)))]
                      (is (true? (every? #(= (:data %) (rebuilt %))
                                         [sa sa2 sb2 one])))
                      ;; a local edit costs what changed: untouched subtrees are not walked
                      (let [big (sync/merge-delta
                                  a
                                  (sync/empty-state a)
                                  (sync/local-delta
                                    a
                                    (sync/empty-state a)
                                    {:big (into {}
                                                (map (fn [i] [i {:v i}]))
                                                (range 1000))
                                     :small {:v 0}}))]
                        (is (= 1
                               (count (sync/local-delta
                                        a
                                        big
                                        (assoc-in (sync/as-data a big)
                                          [:small :v]
                                          1)))))
                        ;; with a paths hint, only those subtrees are compared
                        (let [edited
                                (assoc-in (sync/as-data a big) [:big 5 :v] -5)]
                          (is (= (keys
                                   (sync/local-delta a big edited [[:big 5]]))
                                 (keys (sync/local-delta a big edited))))
                          ;; a hint below a replaced value starts where the value was
                          (let [leafy (sync/merge-delta a
                                                        (sync/empty-state a)
                                                        {[:a] {:value 5
                                                               :hlc [1 0]
                                                               :actor "a"}})]
                            (is (= #{[:a] [:a :b]}
                                   (set (keys (sync/local-delta a
                                                                leafy
                                                                {:a {:b 1}}
                                                                [[:a :b]])))))
                            ;; the clock moves past every timestamp it has seen
                            (is (= [999999 1]
                                   (:clock (sync/merge-delta
                                             a
                                             (sync/empty-state a)
                                             {[:x] {:value 1
                                                    :hlc [999999 0]
                                                    :actor "z"}}))))
                            ;; slice: the part of the state under some paths
                            (is (= [[:posts {:id 1} :title]]
                                   (keys (sync/slice a
                                                     sa2
                                                     [[:posts {:id 1}
                                                       :title]]))))
                            ;; restrict keeps a cell only where the subscriber's tree shows the same value
                            (let [rt (fn rt
                                       ([r d tree] (rt r d tree nil))
                                       ([r d tree seen]
                                        (first (sync/restrict
                                                 r
                                                 d
                                                 (visibility/shown-by tree)
                                                 seen))))]
                              (is (= da
                                     (rt a da {:posts {{:id 1} {:title "A"}}})))
                              (is (= {}
                                     (rt a
                                         da
                                         {:posts {{:id 1} {:title
                                                             "redacted"}}})))
                              (is (= {}
                                     (rt a da {:posts {{:id 1} {:tags [:y]}}})))
                              ;; and a tombstone only where the path is gone
                              (let [tomb {[:posts {:id 1} :title] {:deleted true
                                                                   :hlc [1 0]
                                                                   :actor "a"}}]
                                (is (= tomb (rt a tomb {:posts {{:id 1} {}}})))
                                (is (= {}
                                       (rt a
                                           tomb
                                           {:posts {{:id 1}
                                                      {:title "still here"}}})))
                                ;; with declared collections, restrict remembers the entities it let
                                ;; through, and passes a removal inside an entity only when it was sent
                                (let [ac (replica {:actor "a"
                                                   :collections {[:posts] :id}
                                                   :now #(deref clock)})]
                                  (is (= #{[:posts {:id 1}]}
                                         (second (sync/restrict
                                                   ac
                                                   da
                                                   (visibility/shown-by
                                                     {:posts {{:id 1} {:title
                                                                         "A"}}})
                                                   nil))))
                                  (is (= tomb
                                         (rt ac
                                             tomb
                                             {:posts {{:id 1} {}}}
                                             #{[:posts {:id 1}]})))
                                  (is (= {} (rt ac tomb {:posts {}} #{})))
                                  ;; removing the entity itself forgets it
                                  (is (= #{}
                                         (second
                                           (sync/restrict
                                             ac
                                             {[:posts {:id 1}] {:deleted true
                                                                :hlc [1 0]
                                                                :actor "a"}}
                                             (visibility/shown-by {:posts {}})
                                             #{[:posts {:id 1}]}))))
                                  ;; validate: what a client may send
                                  (is (= {:actor "a"} (sync/validate ac da)))
                                  (is (like? #"above a collection"
                                             (-> (sync/validate
                                                   ac
                                                   {[:posts] {:value []
                                                              :hlc [1 0]
                                                              :actor "a"}})
                                                 :error
                                                 :message)))
                                  (is (like? #"addressed by"
                                             (-> (sync/validate
                                                   ac
                                                   {[:posts {:title "x"} :title]
                                                      {:value 1
                                                       :hlc [1 0]
                                                       :actor "a"}})
                                                 :error
                                                 :message)))
                                  (is (like? #"variable"
                                             (-> (sync/validate
                                                   ac
                                                   {['?_ :x] {:value 1
                                                              :hlc [1 0]
                                                              :actor "a"}})
                                                 :error
                                                 :message)))
                                  (is (like? #":hlc"
                                             (-> (sync/validate ac
                                                                {[:x] {:value 1
                                                                       :hlc [1]
                                                                       :actor
                                                                         "a"}})
                                                 :error
                                                 :message)))
                                  (is (= :clock-drift
                                         (-> (sync/validate
                                               ac
                                               {[:x] {:value 1
                                                      :hlc [999999999 0]
                                                      :actor "a"}})
                                             :error
                                             :type)))
                                  ;;---------------------------------------------------------------------------
                                  ;; collections
                                  ;;---------------------------------------------------------------------------
                                  (let [c (replica {:actor "c"
                                                    :collections {[:posts]
                                                                    :post/id}
                                                    :now #(deref clock)})
                                        ;; a vector at a collection path is stored by id
                                        dc (sync/local-delta
                                             c
                                             (sync/empty-state c)
                                             {:posts [{:post/id 2 :title "two"}
                                                      {:post/id 1
                                                       :title "one"}]})]
                                    (is (= #{[:posts {:post/id 1} :post/id]
                                             [:posts {:post/id 1} :title]
                                             [:posts {:post/id 2} :post/id]
                                             [:posts {:post/id 2} :title]}
                                           (sync/delta-paths c dc)))
                                    (let [sc (sync/merge-delta c
                                                               (sync/empty-state
                                                                 c)
                                                               dc)
                                          posts (:posts (sync/as-data c sc))]
                                      ;; it iterates in id order and looks up by query
                                      (is (= [{:post/id 1 :title "one"}
                                              {:post/id 2 :title "two"}]
                                             (vec posts)))
                                      (is (= {:post/id 2 :title "two"}
                                             (get posts {:post/id 2})))
                                      (is (= {:post/id 1 :title "one"}
                                             (get posts {:title "one"})))
                                      (is (= posts
                                             [{:post/id 1 :title "one"}
                                              {:post/id 2 :title "two"}]))
                                      ;; patterns read it both ways
                                      (is (= '{all [{:post/id 1 :title "one"}
                                                    {:post/id 2 :title "two"}]}
                                             (:result (evaluation/run
                                                        '{:posts ?all}
                                                        (sync/as-data c sc)))))
                                      (is (= '{t "two"}
                                             (:result (evaluation/run
                                                        '{:posts {{:post/id 2}
                                                                    {:title
                                                                       ?t}}}
                                                        (sync/as-data c sc)))))
                                      ;; edits: update one attribute, add, remove
                                      (swap! clock inc)
                                      (let [edited (-> (sync/as-data c sc)
                                                       (assoc-in [:posts
                                                                  {:post/id 1}
                                                                  :title]
                                                                 "ONE")
                                                       (update :posts
                                                               conj
                                                               {:post/id 3
                                                                :title "three"})
                                                       (update :posts
                                                               assoc
                                                               {:post/id 2}
                                                               nil))
                                            dc2 (sync/local-delta c sc edited)]
                                        ;; a removed entity is one tombstone
                                        (is (= [[[:posts {:post/id 1} :title]
                                                 nil]
                                                [[:posts {:post/id 2}] true]
                                                [[:posts {:post/id 3} :post/id]
                                                 nil]
                                                [[:posts {:post/id 3} :title]
                                                 nil]]
                                               (sort-by
                                                 str
                                                 (map (juxt key
                                                            (comp :deleted val))
                                                   dc2))))
                                        (is (= [{:post/id 1 :title "ONE"}
                                                {:post/id 3 :title "three"}]
                                               (vec (:posts (sync/as-data
                                                              c
                                                              (sync/merge-delta
                                                                c
                                                                sc
                                                                dc2))))))
                                        ;; which removes attributes this replica never had, e.g. hidden ones
                                        (let [with-secret
                                                (sync/merge-delta
                                                  c
                                                  sc
                                                  {[:posts {:post/id 2} :secret]
                                                     {:value "s"
                                                      :hlc [1 0]
                                                      :actor "server"}})]
                                          (is (= [{:post/id 1 :title "ONE"}
                                                  {:post/id 3 :title "three"}]
                                                 (vec (:posts
                                                        (sync/as-data
                                                          c
                                                          (sync/merge-delta
                                                            c
                                                            with-secret
                                                            dc2))))))
                                          ;; an entity takes attribute cells, or a tombstone, not a value
                                          (is (like? #"an entity takes"
                                                     (-> (sync/validate
                                                           c
                                                           {[:posts
                                                             {:post/id 2}]
                                                              {:value 1
                                                               :hlc [1 0]
                                                               :actor "c"}})
                                                         :error
                                                         :message)))
                                          (is (= {:actor "c"}
                                                 (sync/validate
                                                   c
                                                   {[:posts {:post/id 2}]
                                                      {:deleted true
                                                       :hlc [1 0]
                                                       :actor "c"}})))
                                          ;; an empty collection is still there
                                          (is (= []
                                                 (vec (:posts
                                                        (sync/as-data
                                                          c
                                                          (sync/empty-state
                                                            c))))))
                                          ;;---------------------------------------------------------------------------
                                          ;; merge types
                                          ;;---------------------------------------------------------------------------
                                          (let [typed {:collections {[:posts]
                                                                       :post/id}
                                                       :types
                                                         {'[:posts ?_ :likes]
                                                            :counter
                                                          '[:posts ?_ :tags]
                                                            :set}}
                                                x (replica (assoc typed
                                                             :actor "x"
                                                             :now #(deref
                                                                     clock)))
                                                y (replica (assoc typed
                                                             :actor "y"
                                                             :now #(deref
                                                                     clock)))
                                                base (sync/merge-delta
                                                       x
                                                       (sync/empty-state x)
                                                       (sync/local-delta
                                                         x
                                                         (sync/empty-state x)
                                                         {:posts [{:post/id 1
                                                                   :likes 0
                                                                   :tags
                                                                     #{:a}}]}))
                                                edit (fn edit [r st f]
                                                       (sync/local-delta
                                                         r
                                                         st
                                                         (update-in
                                                           (sync/as-data r st)
                                                           [:posts {:post/id 1}]
                                                           f)))
                                                both (fn both [r st & deltas]
                                                       (reduce
                                                         #(sync/merge-delta
                                                            r
                                                            %1
                                                            %2)
                                                         st
                                                         deltas))]
                                            ;; counters: concurrent increments all count, in any order
                                            (swap! clock inc)
                                            (let [lx (edit
                                                       x
                                                       base
                                                       #(update % :likes + 2))
                                                  ly (edit
                                                       y
                                                       base
                                                       #(update % :likes inc))]
                                              (is (= 3
                                                     (get-in
                                                       (sync/as-data
                                                         x
                                                         (both x base lx ly))
                                                       [:posts {:post/id 1}
                                                        :likes])))
                                              (is (= 3
                                                     (get-in
                                                       (sync/as-data
                                                         y
                                                         (both y base ly lx))
                                                       [:posts {:post/id 1}
                                                        :likes])))
                                              ;; decrements too, and merging twice changes nothing
                                              (let [s3 (both x base lx ly)
                                                    lx2
                                                      (edit
                                                        x
                                                        s3
                                                        #(update % :likes - 1))]
                                                (is
                                                  (= 2
                                                     (get-in
                                                       (sync/as-data
                                                         x
                                                         (both x s3 lx2 lx2 ly))
                                                       [:posts {:post/id 1}
                                                        :likes])))
                                                ;; sets: concurrent adds both stay
                                                (let [tx (edit x
                                                               base
                                                               #(update
                                                                  %
                                                                  :tags
                                                                  conj
                                                                  :b))
                                                      ty (edit y
                                                               base
                                                               #(update
                                                                  %
                                                                  :tags
                                                                  conj
                                                                  :c))]
                                                  (is
                                                    (= #{:a :b :c}
                                                       (get-in
                                                         (sync/as-data
                                                           x
                                                           (both x base tx ty))
                                                         [:posts {:post/id 1}
                                                          :tags])))
                                                  ;; x adds :q and later removes it; y, not having seen x's add, adds :q
                                                  ;; too. The remove only covers the add it saw, so :q stays (add wins).
                                                  (let [xq (edit x
                                                                 base
                                                                 #(update
                                                                    %
                                                                    :tags
                                                                    conj
                                                                    :q))
                                                        sx (both x base xq)
                                                        rx (edit x
                                                                 sx
                                                                 #(update
                                                                    %
                                                                    :tags
                                                                    disj
                                                                    :q))
                                                        ay (edit y
                                                                 base
                                                                 #(update
                                                                    %
                                                                    :tags
                                                                    conj
                                                                    :q))]
                                                    (is
                                                      (= #{:a :q}
                                                         (get-in
                                                           (sync/as-data
                                                             x
                                                             (both x sx rx ay))
                                                           [:posts {:post/id 1}
                                                            :tags])))
                                                    (is (= #{:a :q}
                                                           (get-in (sync/as-data
                                                                     y
                                                                     (both
                                                                       y
                                                                       base
                                                                       ay
                                                                       rx
                                                                       xq))
                                                                   [:posts
                                                                    {:post/id 1}
                                                                    :tags])))
                                                    ;; a remove that saw every add removes the element
                                                    (is (= #{:a}
                                                           (get-in
                                                             (sync/as-data
                                                               x
                                                               (both x sx rx))
                                                             [:posts
                                                              {:post/id 1}
                                                              :tags])))
                                                    ;; a source giving a vector for a set is the same set: no change
                                                    (is (= {}
                                                           (sync/local-delta
                                                             x
                                                             base
                                                             (assoc-in
                                                               (sync/as-data
                                                                 x
                                                                 base)
                                                               [:posts
                                                                {:post/id 1}
                                                                :tags]
                                                               [:a]))))
                                                    ;; restrict holds back a counter or set delta where the subscriber is shown another value, or none
                                                    (is
                                                      (=
                                                        0
                                                        (count
                                                          (first
                                                            (sync/restrict
                                                              x
                                                              lx
                                                              (visibility/shown-by
                                                                {:posts
                                                                   {{:post/id 1}
                                                                      {:likes
                                                                         99}}})
                                                              nil)))))
                                                    (is
                                                      (=
                                                        0
                                                        (count
                                                          (first
                                                            (sync/restrict
                                                              x
                                                              lx
                                                              (visibility/shown-by
                                                                {:posts
                                                                   {{:post/id 1}
                                                                      {}}})
                                                              nil)))))
                                                    ;; a :counter path takes counter cells, with this actor's totals only
                                                    (is (like?
                                                          #"takes a :counter"
                                                          (-> (sync/validate
                                                                x
                                                                {[:posts
                                                                  {:post/id 1}
                                                                  :likes]
                                                                   {:value 5
                                                                    :hlc [1 0]
                                                                    :actor
                                                                      "x"}})
                                                              :error
                                                              :message)))
                                                    (is (= :invalid-delta
                                                           (->
                                                             (sync/validate
                                                               x
                                                               {[:posts
                                                                 {:post/id 1}
                                                                 :likes]
                                                                  {:counter
                                                                     {"y" {:p 9
                                                                           :n
                                                                             0}}
                                                                   :hlc [1 0]
                                                                   :actor "x"}})
                                                             :error
                                                             :type)))
                                                    (is (= "x"
                                                           (:actor
                                                             (sync/validate
                                                               x
                                                               lx))))
                                                    ;; a counter must be a number
                                                    (is
                                                      (like?
                                                        #:error{:message
                                                                  "A :counter must be a number"}
                                                        (thrown
                                                          (fn []
                                                            (edit
                                                              x
                                                              base
                                                              #(assoc %
                                                                 :likes
                                                                   "many"))))))))))))))))))))))))))))))))

#?(:clj
     (t/deftest cell-problem-kept-1
       (t/is
         (= (let [r (replica {:actor "x"
                              :now (constantly 1000)
                              :types {[:n] :counter}})]
              (sync/validate r
                             {[:n] {:counter {[[3 0] "c"] {:p 1 :n 0}}
                                    :hlc [3 0]
                                    :actor "c"
                                    :removed [[2 0] "b"]}}))
            {:error
               {:type :invalid-delta
                :message
                  "[:n]: a client's :counter or :set cell has no :removed"}}))))

#?(:clj (t/deftest cell-problem-kept-2
          (t/is (= (let [r (replica {:actor "x"
                                     :collections {[:posts] :post/id}
                                     :types {'[:posts ?_ :likes] :counter}})
                         l [:posts {:post/id 1} :likes]]
                     (get-in (sync/as-data
                               r
                               (reduce (fn [s x] (sync/merge-delta r s x))
                                 (sync/empty-state r)
                                 [{l {:deleted true :hlc [2 0] :actor "b"}}
                                  {l {:counter {"c" {:p 1 :n 0}}
                                      :hlc [3 0]
                                      :actor "c"}}]))
                             l))
                   0))))

#?(:clj (t/deftest cell-problem-kept-3
          (t/is
            (=
              (let [r (replica {:actor "x"
                                :collections {[:posts] :post/id}
                                :types {'[:posts ?_ :likes] :counter}})
                    p [:posts {:post/id 1} :likes]
                    perms (fn perms [xs]
                            (if (seq xs)
                              (for [x xs q (perms (remove #{x} xs))] (cons x q))
                              [[]]))
                    c (fn [k t n]
                        {p {:counter {k {:p n :n 0}} :hlc [t 0] :actor "a"}})
                    ds [(c "a" 1 100) {p {:deleted true :hlc [2 0] :actor "b"}}
                        (c "c" 3 10) (c [[4 0] "a"] 4 1)]]
                (count (set (map (fn [ds]
                                   (get-in (sync/as-data
                                             r
                                             (reduce (fn [s x]
                                                       (sync/merge-delta r s x))
                                               (sync/empty-state r)
                                               ds))
                                           p))
                              (perms ds)))))
              1))))

#?(:clj (t/deftest set-seen-kept-1
          (t/is (= (let [t (atom 1000)
                         r (replica {:actor "c"
                                     :types '{[:m :tags] :set}
                                     :now (fn [] (swap! t + 10))})
                         s (sync/merge-delta
                             r
                             (sync/empty-state r)
                             {[:m :tags] {:set {:a {:add #{[[1 0] "x"]}}}
                                          :hlc [1 0]
                                          :actor "x"}
                              [:m] {:deleted true :hlc [4 0] :actor "y"}})]
                     (:data (sync/merge-delta
                              r
                              s
                              (sync/local-delta r s {:m {:tags #{:a}}}))))
                   {:m {:tags #{:a}}}))))

#?(:clj (t/deftest set-seen-kept-2
          (t/is
            (= (let [t (atom 1000)
                     r (replica {:actor "c"
                                 :collections {[:posts] :id}
                                 :types '{[:posts ?_ :meta :info :tags] :set}
                                 :now (fn [] (swap! t + 10))})
                     step (fn [s after]
                            (sync/merge-delta r s (sync/local-delta r s after)))
                     post {:id 1 :meta {:info {:tags #{:a :b} :lang "en"}}}]
                 (:data (reduce step
                          (sync/empty-state r)
                          [{:posts [post]} {:posts []} {:posts [post]}])))
               {:posts {{:id 1} {:id 1
                                 :meta {:info {:tags #{:a :b}
                                               :lang "en"}}}}}))))

#?(:clj (t/deftest set-seen-kept-3
          (t/is
            (= (let [t (atom 1000)
                     r (replica {:actor "c"
                                 :collections {[:posts] :id}
                                 :types '{[:posts ?_ :tags] :set}
                                 :now (fn [] (swap! t + 10))})
                     step
                       (fn [s after]
                         (sync/merge-delta r s (sync/local-delta r s after)))]
                 (:data (reduce step
                          (sync/empty-state r)
                          [{:posts [{:id 1 :title "t" :tags #{:a}}]}
                           {:posts [{:id 1 :title "t"}]}
                           {:posts [{:id 1 :title "t" :tags #{}}]}])))
               {:posts {{:id 1} {:id 1 :title "t" :tags #{}}}}))))

#?(:clj (t/deftest cells-for-kept-1
          (t/is (= (let [r (replica {:actor "c"
                                     :now (constantly 1000)
                                     :types {[:a :b :t] :set}})
                         s (sync/empty-state r)]
                     (sync/as-data
                       r
                       (sync/merge-delta
                         r
                         s
                         (sync/local-delta r s {:a {:b {:t #{}}} :n 1}))))
                   {:a {:b {:t #{}}} :n 1}))))

#?(:clj (t/deftest cells-for-kept-2
          (t/is (= (let [r (replica {:actor "c"
                                     :now (constantly 1000)
                                     :collections {[:posts] :id}
                                     :types '{[:posts ?_ :tags] :set}})
                         s (sync/empty-state r)]
                     (sync/local-delta r s {:posts [{:id 1 :tags #{}}]}))
                   {[:posts {:id 1} :id] {:value 1 :hlc [1000 0] :actor "c"}
                    [:posts {:id 1} :tags]
                      {:set {} :hlc [1000 0] :actor "c"}}))))

#?(:clj (t/deftest cells-for-kept-3
          (t/is (= (let [r (replica {:actor "s"
                                     :now (constantly 1000)
                                     :collections {[:posts] :id}
                                     :types '{[:posts ?_ :tags] :set}})]
                     (sync/source-delta r
                                        (sync/empty-state r)
                                        {:posts [{:id 1 :tags #{}}]}
                                        [[:posts]]
                                        #{}))
                   {[:posts {:id 1} :id] {:value 1 :hlc [0 0] :actor "s"}
                    [:posts {:id 1} :tags] {:set {} :hlc [0 0] :actor "s"}}))))

#?(:clj (t/deftest replaced-leaves-kept-1
          (t/is (= (let [r (replica {:actor "c"
                                     :collections {[:posts] :post/id}
                                     :now (constantly 1700000000000)})
                         s (sync/empty-state r)
                         d (sync/local-delta r
                                             s
                                             (update (sync/as-data r s)
                                                     :posts
                                                     conj
                                                     {:post/id {:org 1 :n 2}
                                                      :title "x"}))]
                     (let [v (sync/validate r d)]
                       (or (get-in v [:error :type]) v)))
                   :invalid-delta))))

#?(:clj (t/deftest replaced-leaves-kept-2
          (t/is
            (= (let [r (replica {:actor "c"
                                 :collections {[:board :posts] :id}
                                 :now (constantly 1700000000000)})
                     cell (fn [v] {:value v :hlc [1000 0] :actor "s"})
                     s (sync/merge-delta r
                                         (sync/empty-state r)
                                         {[:board :name] (cell "b")
                                          [:board :posts {:id 1} :id] (cell 1)
                                          [:board :posts {:id 1} :title]
                                            (cell "a")})]
                 (sync/delta-paths
                   r
                   (sync/local-delta r s (dissoc (sync/as-data r s) :board))))
               #{[:board :posts {:id 1}] [:board :name]}))))

#?(:clj
     (t/deftest replaced-leaves-kept-3
       (t/is
         (= (let [r (replica {:actor "c"
                              :collections {[:posts] :id}
                              :now (constantly 1700000000000)})
                  cell (fn [v] {:value v :hlc [1000 0] :actor "s"})
                  known {[:posts {:id 1} :id] (cell 1)
                         [:posts {:id 1} :title] (cell "a")}
                  s (sync/merge-delta r (sync/empty-state r) known)
                  server
                    (sync/merge-delta r s {[:posts {:id 1} :hidden] (cell "h")})
                  d (sync/local-delta r s (dissoc (sync/as-data r s) :posts))]
              (mapv #(into {} %)
                (:posts (sync/as-data r (sync/merge-delta r server d)))))
            []))))
