(ns sg.flybot.lasagna.sync-test
  "clojure.test suite, runs on CLJ and CLJS (node). The RCT blocks in the
   source cover the details; this suite runs every piece on both platforms."
  (:require [clojure.test :refer [deftest is testing]]
            [sg.flybot.lasagna.pattern.sandbox :as sandbox]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.sync.edn :as sync-edn]
            [sg.flybot.lasagna.sync.editscript :as es]
            [sg.flybot.lasagna.sync.hlc :as hlc]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.server :as server]
            [sg.flybot.lasagna.sync.store :as store]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.value :as value]
            [sg.flybot.lasagna.sync.visibility :as visibility]
            [sg.flybot.lasagna.sync.subscription :as subscription]
            [sg.flybot.lasagna.sync.client-view :as client-view]))

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- lookup-coll
  "A lasagna-like collection over `(entities)`: lookup by query and seq."
  [entities]
  (let [find-q (fn [q] (first (filter #(every? (fn [[k v]] (= v (get % k))) q) (entities))))]
    (reify
      #?@(:clj  [clojure.lang.ILookup
                 (valAt [_ q] (find-q q))
                 (valAt [_ q nf] (or (find-q q) nf))
                 clojure.lang.Seqable
                 (seq [_] (seq (entities)))]
          :cljs [ILookup
                 (-lookup [_ q] (find-q q))
                 (-lookup [_ q nf] (or (find-q q) nf))
                 ISeqable
                 (-seq [_] (seq (entities)))]))))

(defn- callback-result
  "Run an async operation with a callback and return what it was called
   with (the stores and in-memory transports here call back synchronously)."
  [f & args]
  (let [r (atom ::none)]
    (apply f (concat args [#(reset! r %)]))
    @r))

;;=============================================================================
;; Patterns
;;=============================================================================

(deftest run-test
  (testing "bindings as plain data"
    (is (= {:result '{a 1}} (evaluation/run '{:a ?a} {:a 1})))
    (is (= {:result '{rest [2 3]}}
           (evaluation/run '{:xs [?_ ?rest*]} {:xs '(1 2 3)}))))
  (testing "a bound collection object becomes a vector"
    (is (= {:result '{all [{:id 1}]}}
           (evaluation/run '{:c ?all}
                           {:c (lookup-coll (constantly [{:id 1}]))}))))
  (testing "sandboxed by default"
    (is (= {:result '{a 2}} (evaluation/run '{:a (?a :when even?)} {:a 2})))
    (is (= :invalid-pattern
           (-> (evaluation/run '{:a (?a :when slurp)} {:a 1})
               :error
               :type))))
  (testing "failures are data"
    (is (= :match-failure
           (-> (evaluation/run '{:a {:b ?b}} {:a 1})
               :error
               :type)))))

(deftest reads-test
  (let [rs (path/reads '{:member {:posts {{:post/id 1} ?p}}})]
    (is (= #{[:member :posts {:post/id 1}]} rs))
    (is (path/affected? rs [['?_ :posts {:post/id 1} :title]]))
    (is (not (path/affected? rs [['?_ :posts {:post/id 2}]])))
    (is (path/affected? rs nil))))

;;=============================================================================
;; :view mode
;;=============================================================================

(deftest view-mode-test
  (doseq [delta [sync/replace-delta (es/delta)]]
    (testing (str "with "
                  (if (= delta sync/replace-delta) "replace" "editscript")
                  " deltas")
      (let [db (atom {:posts [{:id 1}]})
            data #(deref db)
            [reg msgs] (sync/subscribe (sync/registry {:delta delta
                                                       :history
                                                         (sync/memory-history)})
                                       :s
                                       {:pattern '{:posts ?p} :data data})
            c (reduce sync/receive (sync/client {:delta delta}) msgs)
            _ (swap! db update :posts conj {:id 2})
            [reg msgs] (sync/notify reg {:changes [[:posts]]})
            c (reduce sync/receive c msgs)]
        (is (= '{p [{:id 1} {:id 2}]} (:result (client-view/view c :s))))
        (testing "a gap is detected"
          (is (= #{:s}
                 (client-view/stale
                   (sync/receive
                     c
                     {:type :push :sub :s :base 99 :version 100 :delta nil})))))
        (testing "reconnecting with a version resumes from history"
          (swap! db update :posts conj {:id 3})
          (let [[reg _] (sync/notify reg)
                [_ msgs] (sync/subscribe
                           reg
                           :s
                           {:pattern '{:posts ?p} :data data :version 2})
                c (reduce sync/receive c msgs)]
            (is (= [:push :resumed] (map :type msgs)))
            (is (= '{p [{:id 1} {:id 2} {:id 3}]}
                   (:result (client-view/view c :s))))))))))

;;=============================================================================
;; Replicas
;;=============================================================================

(deftest hlc-test
  (is (= [200 0] (hlc/tick [100 0] 200)))
  (is (= [100 1] (hlc/tick [100 0] 50)))
  (is (= [150 3] (hlc/observe [100 0] [150 2] 120))))

(def ^:private layout
  {:collections {[:posts] :post/id}
   :types       {'[:posts ?_ :likes] :counter
                 '[:posts ?_ :tags]  :set}})

(defn- replica [actor]
  (lww/replica (assoc layout :actor actor)))

(defn- edit [r st f]
  (sync/local-delta r st (f (sync/as-data r st))))

(deftest lww-test
  (let [a (replica "a")
        b (replica "b")
        st (sync/merge-delta
             a
             (sync/empty-state a)
             (edit a
                   (sync/empty-state a)
                   (constantly
                     {:posts [{:post/id 1 :title "one" :likes 0 :tags #{:x}}
                              {:post/id 2 :title "two" :likes 0 :tags #{}}]})))
        both (fn [r & ds] (reduce #(sync/merge-delta r %1 %2) st ds))
        post #(get-in (sync/as-data a %) [:posts {:post/id 1}])]
    (testing "collections read whole or by key"
      (let [posts (:posts (sync/as-data a st))]
        (is (= [1 2] (map :post/id posts)))
        (is (= "two" (:title (get posts {:post/id 2}))))
        (is (= '{t "one"}
               (:result (evaluation/run '{:posts {{:post/id 1} {:title ?t}}}
                                        (sync/as-data a st)))))))
    (testing "concurrent edits to different attributes both survive"
      (let [da (edit a st #(assoc-in % [:posts {:post/id 1} :title] "A"))
            db (edit b st #(update-in % [:posts {:post/id 1} :tags] conj :y))]
        (is (= (post (both a da db)) (post (both a db da))))
        (is (= {:title "A" :tags #{:x :y}}
               (select-keys (post (both a da db)) [:title :tags])))))
    (testing "counters add up"
      (let [da (edit a st #(update-in % [:posts {:post/id 1} :likes] + 2))
            db (edit b st #(update-in % [:posts {:post/id 1} :likes] inc))]
        (is (= 3 (:likes (post (both a da db)))))))
    (testing "removing an entity"
      (let [d (edit a st #(update % :posts assoc {:post/id 2} nil))]
        (is (= [1] (map :post/id (:posts (sync/as-data a (both a d))))))))))

(defrecord Point [x])

(defn- utf8 [s]
  #?(:clj  (.getBytes ^String s "UTF-8")
     :cljs (.encode (js/TextEncoder.) s)))

(deftest byte-arrays-test
  (testing "lww compares byte arrays by their bytes, anywhere in a leaf"
    (let [r (lww/replica {:actor "b" :collections {[:files] :path}})
          d (sync/local-delta
              r
              (sync/empty-state r)
              {:files [{:path "a" :content (utf8 "hi") :parts [(utf8 "x")]}]})
          s (sync/merge-delta r (sync/empty-state r) d)]
      (is (= {}
             (sync/local-delta
               r
               s
               {:files [{:path "a" :content (utf8 "hi") :parts [(utf8 "x")]}]}))
          "the same bytes again are no edit")
      (is (= 1
             (count (sync/local-delta r
                                      s
                                      {:files [{:path "a"
                                                :content (utf8 "ho")
                                                :parts [(utf8 "x")]}]}))))
      (is (= 1
             (count (sync/local-delta r
                                      s
                                      {:files [{:path "a"
                                                :content (utf8 "hi")
                                                :parts [(utf8 "y")]}]})))
          "inside a vector too")
      (let [again (update-vals d
                               (fn [cell]
                                 (update cell
                                         :value
                                         #(cond (string? %) %
                                                (vector? %) [(utf8 "x")]
                                                :else (utf8 "hi")))))]
        (is (identical? (:data s) (:data (sync/merge-delta r s again)))
            "the same cell again, its bytes in other arrays, changes nothing"))
      (is (= (count d)
             (count (first (sync/restrict r
                                          d
                                          (visibility/shown-by
                                            {:files {{:path "a"}
                                                       {:path "a"
                                                        :content (utf8 "hi")
                                                        :parts [(utf8 "x")]}}})
                                          nil))))
          "a push is kept where the subscriber's tree shows the same bytes")))
  (testing "same-value?"
    (is (value/same-value? {:a [1 (utf8 "hi")]} {:a [1 (utf8 "hi")]}))
    (is (not (value/same-value? (utf8 "hi") (utf8 "ho"))))
    (is (not (value/same-value? [1 2] [1 3])))
    (is (not (value/same-value? {:a 1} {:a 1 :b 2})))
    (is (value/same-value? #{(utf8 "x") (utf8 "y")} #{(utf8 "y") (utf8 "x")})
        "in sets too")
    (is (not (value/same-value? #{(utf8 "x") (utf8 "y")}
                                (hash-set (utf8 "x") (utf8 "x")))))
    (is (not (value/same-value? {:x 1} (->Point 1)))
        "a record is not a plain map")
    (is (value/same-value? (->Point (utf8 "hi")) (->Point (utf8 "hi"))))
    #?(:cljs (is (value/same-value? (js/Uint8Array. #js [255])
                                    (js/Int8Array. #js [-1]))
                 "bytes, signed or not"))
    #?(:cljs (is (not (value/same-value? (js/Float64Array. #js [1])
                                         (js/Float64Array. #js [1])))
                 "only byte arrays, as on the JVM")))
  (testing "digests count the bytes, the same on CLJ and CLJS"
    (is (= (value/digest {:a (utf8 "hi")}) (value/digest {:a (utf8 "hi")})))
    (is (not= (value/digest {:a (utf8 "hi")}) (value/digest {:a (utf8 "ho")})))
    (is (= "3040646571-3888840146-26" (value/digest {:a (utf8 "hé")})))))

(deftest byte-arrays-connection-test
  (let [tree    {:files (lookup-coll #(vector {:path "a" :content (utf8 "hi")}))}
        to-conn (atom [])
        srv     (server/start {:registry (sync/registry {}) :send #(swap! to-conn conj %)})
        c       (conn/connect {:send (fn [m] (server/receive! srv m {:data tree}))})
        pump!   (fn [] (let [ms @to-conn] (reset! to-conn []) (doseq [m ms] (conn/receive! c m))))
        calls   (atom 0)]
    (conn/subscribe! c :f '{:files ?all} {} (fn [_] (swap! calls inc)) (fn [_]))
    (pump!)
    (server/receive! srv {:type :resync :sub :f} {:data tree})
    (pump!)
    (is (= 0 @calls) "a snapshot of the same bytes, read again into new arrays, calls no listener")))

(deftest replica-end-to-end-test
  (let [db (atom {1 {:post/id 1 :title "one" :secret "s"}
                  2 {:post/id 2 :title "two" :secret "s"}})
        posts (fn [redact?]
                (lookup-coll #(map (fn [p] (cond-> p redact? (dissoc :secret)))
                                (sort-by :post/id (vals @db)))))
        tree {:admin {:posts (posts false)} :member {:posts (posts true)}}
        to-conn (atom [])
        srv (server/start
              {:registry (sync/registry {:replica (replica "server")
                                         :source {:posts (posts false)}})
               :send #(swap! to-conn conj %)
               :accept (fn [{:keys [paths after]} cb]
                         (if (some #(= "" (path/get-path after % nil)) paths)
                           (cb {:error {:type :invalid :message "empty"}})
                           (do (doseq [[_ q attr :as p] paths]
                                 (swap! db assoc-in
                                   [(:post/id q) attr]
                                   (path/get-path after p nil)))
                               (cb {:result :ok}))))})
        online? (atom true)
        disk (store/memory-store)
        connect #(conn/connect {:send (fn [m]
                                        (when @online?
                                          (server/receive! srv m {:data tree})))
                                :replica (replica "member")
                                :store disk})
        pump! (fn [c]
                (let [ms @to-conn]
                  (reset! to-conn [])
                  (doseq [m ms] (conn/receive! c m))))
        titles (fn [r] (map :title (get-in r [:result 'all])))
        c1 (connect)
        seen (atom nil)]
    (conn/subscribe! c1
                     :mine
                     '{:posts ?all}
                     {:mode :replica :scope [:member]}
                     #(reset! seen %)
                     #(reset! seen %))
    (pump! c1)
    (testing "the member never receives :secret"
      (is (= ["one" "two"] (titles @seen)))
      (is (not-any? :secret (get-in @seen [:result 'all]))))
    (testing "an accepted change reaches storage"
      (let [r (atom nil)]
        (conn/change! c1
                      :mine
                      #(assoc-in % [:posts {:post/id 1} :title] "ONE")
                      #(reset! r %))
        (is (= ["ONE" "two"] (titles @seen)) "shown at once")
        (pump! c1)
        (is (uuid? (:result @r)))
        (is (= "ONE" (get-in @db [1 :title])))))
    (testing "a rejected change rolls back"
      (let [r (atom nil)]
        (conn/change! c1
                      :mine
                      #(assoc-in % [:posts {:post/id 2} :title] "")
                      #(reset! r %))
        (pump! c1)
        (is (= :invalid
               (-> @r
                   :error
                   :type)))
        (is (= ["ONE" "two"] (titles @seen)))))
    (testing "offline edits survive a restart and reach storage on reconnect"
      (reset! online? false)
      (conn/change! c1
                    :mine
                    #(assoc-in % [:posts {:post/id 2} :title] "TWO")
                    (fn [_]))
      (let [c2 (connect)]
        (is (= {:result #{:mine}} (callback-result conn/restore! c2)))
        (conn/listen! c2 :mine #(reset! seen %))
        (is (= ["ONE" "TWO"] (titles @seen)))
        (reset! online? true)
        (conn/resubscribe! c2 (fn [_]))
        (pump! c2)
        (is (= "TWO" (get-in @db [2 :title])))
        (is (= {} (:pending (conn/view c2 :mine))))))))

#?(:clj
     (deftest unavailable-connection-test
       ;; issue #51, as reproduced: a client that edited offline reconnects
       ;; while its tree cannot be built. It keeps its data and its edit, and
       ;; both reach the server once the tree is back.
       (let [db (atom {1 {:post/id 1 :title "one"} 2 {:post/id 2 :title "two"}})
             posts (lookup-coll #(sort-by :post/id (vals @db)))
             down? (atom false)
             tree (fn []
                    (if @down?
                      (throw (ex-info "db down" {}))
                      {:member {:posts posts}}))
             to-conn (atom [])
             accepts (atom 0)
             acks (atom 0)
             srv (server/start
                   {:registry (sync/registry {:replica (replica "server")
                                              :source {:posts posts}})
                    :send (fn [m]
                            (when (= :ack (:type m)) (swap! acks inc))
                            (swap! to-conn conj m))
                    :accept (fn [{:keys [paths after]} cb]
                              (swap! accepts inc)
                              (doseq [[_ q attr :as p] paths]
                                (swap! db assoc-in
                                  [(:post/id q) attr]
                                  (path/get-path after p nil)))
                              (cb {:result :ok}))})
             online? (atom true)
             c (conn/connect {:send (fn [m]
                                      (when @online?
                                        (server/receive! srv m {:data tree})))
                              :replica (replica "member")
                              :retry-ms [20 50]})
             pump! (fn []
                     (let [ms @to-conn]
                       (reset! to-conn [])
                       (doseq [m ms] (conn/receive! c m))))
             titles #(map :title
                       (get-in (evaluation/run '{:posts ?all}
                                               (conn/data c :mine))
                               [:result 'all]))
             until (fn [f]
                     (loop [i 0]
                       (pump!)
                       (or (f)
                           (when (< i 200) (Thread/sleep 10) (recur (inc i))))))
             done (atom nil)]
         (conn/subscribe! c
                          :mine
                          '{:posts ?all}
                          {:mode :replica :scope [:member]}
                          (fn [_])
                          (fn [_]))
         (pump!)
         (is (= ["one" "two"] (titles)))
         (reset! online? false)
         (conn/change! c
                       :mine
                       #(assoc-in % [:posts {:post/id 2} :title] "TWO")
                       #(reset! done %))
         (reset! down? true)
         (reset! online? true)
         ;; reconnecting again and again while it is down
         (dotimes [_ 3]
           (conn/resubscribe! c (fn [_]))
           (pump!)
           (Thread/sleep 30)
           (pump!))
         (testing
           "while the tree is down: data and the offline edit kept, nothing refused"
           (is (= ["one" "TWO"] (titles)))
           (is (= 1 (count (:pending (conn/view c :mine)))))
           (is (nil? @done)))
         (reset! down? false)
         ;; every retry pending fires before any answer is read
         (Thread/sleep 150)
         (testing "once it is back: the edit reaches the server, and is acked"
           (is (until #(= "TWO" (get-in @db [2 :title]))))
           (is (until #(uuid? (:result @done))))
           (Thread/sleep 150)
           (pump!)
           (is (= [1 1] [@accepts @acks])
               "sent once: one retry at a time, however often it reconnected")
           (is (= {} (:pending (conn/view c :mine))))
           (is (= ["one" "TWO"] (titles))))
         (testing
           "a push missed while it is down, with nothing changing after:
                 the client catches up by itself once it is back"
           (reset! down? true)
           (swap! db assoc-in [1 :title] "ONE")
           (server/notify! srv {:changes [['?_ :posts]]})
           (pump!)
           (is (= ["one" "TWO"] (titles)))
           (reset! down? false)
           (is (until #(= ["ONE" "TWO"] (titles))))))))

(deftest digest-test
  (let [sample {:posts [{:post/id 1
                         :title "héllo 😀"
                         :tags #{:b :a}
                         :n 2.0
                         :x 0.5
                         :u #uuid "00000000-0000-0000-0000-000000000001"}]
                'sym nil
                "k" [true false (list 1 2)]}]
    (is (= "1231947900-3434353281-145" (value/digest sample))
        "the same on CLJ and CLJS")
    (is (= (value/digest sample)
           (value/digest (into {} (reverse (seq sample))))))
    (is (= (value/digest {:a [1 2]})
           (value/digest {:a (lookup-coll (constantly [1 2]))})))
    (is (not= (value/digest {:a 1}) (value/digest {:a 2})))))

(defrecord Money [cents currency])

(def ^:private handlers
  {'test/money {:type Money :write (juxt :cents :currency) :read (fn [[c cur]] (->Money c cur))}})

(deftest edn-handlers-test
  (let [msg {:price (->Money 500 "SGD")
             :tags #{(->Money 1 "USD")}
             :at #inst "2026-12-03T00:00:00.000-00:00"}
        s (sync-edn/write msg {:handlers handlers})]
    (testing "tagged elements, read back on either platform"
      (is (re-find #"#test/money \[500 \"SGD\"\]" s))
      (is (= msg (sync-edn/read s {:handlers handlers}))))
    (testing "a value without a handler fails when written"
      (is (= :no-edn-handler
             (try (sync-edn/write msg)
                  nil
                  (catch #?(:clj Exception
                            :cljs :default)
                    e
                    (:type (ex-data e))))))))
  (testing "digests use the tagged form, the same on CLJ and CLJS"
    (is (= "384610449-630961654-36"
           (value/digest {:price (->Money 500 "SGD")} handlers)))))

(deftest replica-resume-test
  (let [db (atom {1 {:post/id 1 :title "one"}
                  2 {:post/id 2 :title "two"}
                  3 {:post/id 3 :title "three"}})
        hidden (atom #{})
        all (lookup-coll #(sort-by :post/id (vals @db)))
        tree {:member {:posts (lookup-coll #(remove (comp @hidden :post/id)
                                              (sort-by :post/id (vals @db))))}}
        sub {:pattern '{:posts ?all} :mode :replica :scope [:member] :data tree}
        [reg ms] (sync/subscribe (sync/registry {:replica (replica "server")
                                                 :source {:posts all}
                                                 :history
                                                   (sync/memory-history)})
                                 :s
                                 sub)
        c (reduce sync/receive (sync/client {:replica (replica "c")}) ms)
        titles (fn [c]
                 (map :title
                   (get-in (evaluation/run '{:posts ?all}
                                           (sync/replica-data c :s))
                           [:result 'all])))
        reg (subscription/detach reg :s 0)
        ;; while the client is away: an edit and a deletion
        _ (swap! db assoc-in [1 :title] "ONE")
        _ (swap! db dissoc 3)
        [reg _] (sync/notify reg {:changes [['?_ :posts]]})]
    (testing "nothing revoked: the client resumes, without a snapshot"
      (let [[_ ms] (sync/subscribe reg :s (assoc sub :version 1))
            c (reduce sync/receive c ms)]
        (is (= [:push :resumed] (map :type ms)))
        (is (= #{} (client-view/stale c)))
        (is (= ["ONE" "two"] (titles c)))))
    (testing
      "the tree no longer shows post 2: resuming leaves the client stale,
              and the resync drops the post"
      (reset! hidden #{2})
      (let [[reg ms] (sync/subscribe reg :s (assoc sub :version 1))
            c (reduce sync/receive c ms)
            _ (is (= #{:s} (client-view/stale c)))
            [_ ms] (sync/resync reg :s)
            c (reduce sync/receive c ms)]
        (is (= #{} (client-view/stale c)))
        (is (= ["ONE"] (titles c)))))))

(deftest view-resume-test
  (let [hidden (atom #{})
        data (fn []
               {:posts (vec (remove (comp @hidden :id) [{:id 1} {:id 2}]))})
        sub {:pattern '{:posts ?p} :data data}
        [reg ms] (sync/subscribe (sync/registry {:history
                                                   (sync/memory-history)})
                                 :s
                                 sub)
        c (reduce sync/receive (sync/client) ms)
        reg (subscription/detach reg :s 0)]
    (testing "resuming re-runs the pattern against the subscriber's tree now"
      (reset! hidden #{2})
      (let [[_ ms] (sync/subscribe reg :s (assoc sub :version 1))
            c (reduce sync/receive c ms)]
        (is (= [:push :resumed] (map :type ms)))
        (is (= {:version 2 :result '{p [{:id 1}]}} (client-view/view c :s)))))))

(deftest named-predicate-test
  ;; the server names a predicate, with a regex it controls; patterns from
  ;; clients refer to it by name, in both modes
  (let [resolve  (sandbox/resolver (assoc sandbox/safe-predicates
                                          'slug? #(boolean (re-matches #"[a-z0-9-]+" %))))
        posts    (lookup-coll (constantly [{:post/id 1 :slug "hello-world"}
                                           {:post/id 2 :slug "Not A Slug"}]))
        out      (atom [])
        srv      (server/start {:registry (sync/registry {:replica (replica "server")
                                                          :source  {:posts posts}
                                                          :resolve resolve})
                                :send     #(swap! out conj %)})
        connect  (fn [opts]
                   (conn/connect (merge {:send #(server/receive! srv % {:data {:member {:posts posts}}})
                                         :replica (replica "c")}
                                        opts)))
        deliver! (fn [c] (let [ms @out] (reset! out []) (run! #(conn/receive! c %) ms)))
        pattern  '{:posts {{:post/id 1} {:slug (?s :when slug?)}}}
        result   (fn [c id p opts]
                   (let [r (atom nil)]
                     (conn/subscribe! c id p opts (fn [_]) #(reset! r %))
                     (deliver! c)
                     @r))]
    (testing ":view mode: the server runs it"
      (is (= '{s "hello-world"} (:result (result (connect {}) :v {:member pattern} {})))))
    (testing ":replica mode: the client runs it, with the same names"
      (is (= '{s "hello-world"}
             (:result (result (connect {:resolve resolve}) :r pattern {:mode :replica :scope [:member]})))))
    (testing "a client without the name cannot run the pattern"
      (is (= :invalid-pattern
             (-> (result (connect {}) :r2 pattern {:mode :replica :scope [:member]}) :error :type))))
    (testing "and the predicate does its job"
      (is (= :match-failure
             (-> (result (connect {:resolve resolve}) :r3 '{:posts {{:post/id 2} {:slug (?s :when slug?)}}}
                         {:mode :replica :scope [:member]})
                 :error :type))))))

;;=============================================================================
;; Security: what a replica client may send and receive (PR #42 review)
;;=============================================================================

(defn- secured
  "A registry over posts 1 (public) and 42 (private, hidden from members),
   whose `:secret` members never see; `:m` subscribes to every post a
   member sees, `:one` to post 1 only."
  ([] (secured {}))
  ([opts]
   (let [db      (atom {1  {:post/id 1 :title "one" :secret "s1"}
                        42 {:post/id 42 :title "private" :secret "s42" :private? true}})
         all     (lookup-coll #(sort-by :post/id (vals @db)))
         member  (lookup-coll #(->> (vals @db) (remove :private?) (map (fn [p] (dissoc p :secret)))
                                    (sort-by :post/id)))
         tree    {:member {:posts member}}
         [reg _] (sync/subscribe (sync/registry (merge {:replica (replica "server") :source {:posts all}} opts))
                                 :m {:pattern '{:posts ?all} :mode :replica :scope [:member] :data tree})
         [reg _] (sync/subscribe reg :one {:pattern '{:posts {{:post/id 1} ?p}} :mode :replica
                                           :scope [:member] :data tree})]
     {:db db :reg reg})))

(defn- cell
  ([v] (cell v "m"))
  ([v actor] {:value v :hlc [(hlc/now-ms) 0] :actor actor}))

(defn- proposal-error [reg sub delta]
  (-> (sync/propose reg sub {:change-id :c :delta delta}) :error :type))

(deftest write-authorization-test
  (let [{:keys [reg]} (secured)]
    (testing "a field the subscriber's tree hides cannot be written"
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 1} :secret] (cell "pwned")}))))
    (testing "nor can anything of an entity it does not see"
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 42} :title] (cell "pwned")})))
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 42} :new-field] (cell "x")})))
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 42}] {:deleted true :hlc [(hlc/now-ms) 0] :actor "m"}}))))
    (testing "what it sees can be written; the accept function learns who and with which tree"
      (let [{p :proposal} (sync/propose reg :m {:change-id :c :delta {[:posts {:post/id 1} :title] (cell "ONE")}})]
        (is (= [[:posts {:post/id 1} :title]] (:paths p)))
        (is (= "m" (:actor p)))
        (is (= "one" (:title (get (:posts (:tree p)) {:post/id 1}))))))
    (testing "a new entity goes to the accept function"
      (is (nil? (proposal-error reg :m {[:posts {:post/id 7} :title] (cell "new")})))))
  ;; second review of PR #42: writes follow the read rule, so a write may
  ;; replace only what the tree shows exactly as it is
  (let [{:keys [reg]} (secured)]
    (testing "A, B: a whole-entity cell carrying a hidden field"
      (is (#{:forbidden :invalid-delta}
           (proposal-error reg :m {[:posts {:post/id 1}] (cell {:post/id 1 :title "one" :secret "pwned"})})))
      (is (#{:forbidden :invalid-delta}
           (proposal-error reg :one {[:posts {:post/id 1}] (cell {:post/id 1 :title "one" :secret "pwned"})})))))
  (testing "F: a tree that redacts by value does not let the real value be written"
    (let [[reg _] (sync/subscribe (sync/registry {:replica (replica "server")
                                                  :source  {:posts [{:post/id 1 :title "one" :secret "s1"}]}})
                                  :m {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                      :data {:member {:posts [{:post/id 1 :title "one" :secret "***"}]}}})]
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 1} :secret] (cell "pwned")})))
      (is (nil? (proposal-error reg :m {[:posts {:post/id 1} :title] (cell "ONE")})))))
  (testing "G: without declared collections, a filtered collection cannot be replaced"
    (let [[reg _] (sync/subscribe (sync/registry {:replica (lww/replica {:actor "server"})
                                                  :source  {:posts [{:id 1} {:id 2 :private true}]}})
                                  :m {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                      :data {:member {:posts [{:id 1}]}}})]
      (is (#{:forbidden :invalid-delta} (proposal-error reg :m {[:posts] (cell [])}))))))

(deftest write-check-concurrent-change-test
  ;; issue #62: the check reads the source, then the tree; a change stored
  ;; in between must not make it refuse
  (let [db        (atom {1 {:post/id 1 :title "one" :secret "s"}})
        meanwhile (atom nil)    ; run before the tree is read: a concurrent change
        source    (lookup-coll #(sort-by :post/id (vals @db)))
        tree      (lookup-coll #(do (when-let [f @meanwhile] (f))
                                    (map (fn [p] (dissoc p :secret)) (sort-by :post/id (vals @db)))))
        [reg _]   (sync/subscribe (sync/registry {:replica (replica "server") :source {:posts source}})
                                  :m {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                      :data {:member {:posts tree}}})
        write     {[:posts {:post/id 1} :title] (cell "ONE")}]
    (testing "a change stored between the two reads: checked again, allowed"
      (let [once (atom true)]
        (reset! meanwhile #(when (compare-and-set! once true false)
                             (swap! db assoc-in [1 :title] "other")))
        (is (nil? (proposal-error reg :m write)))))
    (testing "what the tree hides is still refused"
      (reset! meanwhile nil)
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 1} :secret] (cell "pwned")}))))
    (testing "a source that never settles is refused, after a bounded number of checks"
      (let [n (atom 0)]
        (reset! meanwhile #(swap! db assoc-in [1 :title] (str "t" (swap! n inc))))
        (is (= :forbidden (proposal-error reg :m write)))
        (is (= 5 @n) "five checks")))))

(deftest unavailable-tree-test
  ;; issue #51: a subscriber's tree that cannot be built, e.g. its database
  ;; failed, is unavailable: never an empty tree, never a refusal
  (let [db (atom {1 {:post/id 1 :title "one"} 2 {:post/id 2 :title "two"}})
        down? (atom false)
        all (lookup-coll #(sort-by :post/id (vals @db)))
        tree
          (fn []
            (if @down? (throw (ex-info "db down" {})) {:member {:posts all}}))
        sub {:pattern '{:posts ?all}
             :mode :replica
             :scope [:member]
             :data tree
             :retry true}
        reg0 (sync/registry {:replica (replica "server")
                             :source {:posts all}
                             :history (sync/memory-history)})
        titles (fn [c]
                 (map :title
                   (get-in (evaluation/run '{:posts ?all}
                                           (sync/replica-data c :s))
                           [:result 'all])))
        types (fn [ms] (mapv (juxt :type (comp :type :error)) ms))
        again (fn [reg c]
                (sync/subscribe reg
                                :s
                                (assoc sub
                                  :version (:version (client-view/view c :s)))))
        edit {[:posts {:post/id 2} :title] (cell "TWO")}]
    (testing
      "subscribing while it is down: :unavailable, but subscribed, so a
              change it resends is :unavailable too, not unknown"
      (reset! down? true)
      (let [[reg ms] (sync/subscribe reg0 :s sub)]
        (is (= [[:error :unavailable]] (types ms)))
        (is (= #{:s} (subscription/subscriptions reg)))
        (is (= :unavailable (proposal-error reg :s edit)))
        (testing "and a snapshot when it subscribes again, once it is back"
          (reset! down? false)
          (is (= [:snapshot]
                 (map :type (second (sync/subscribe reg :s sub))))))))
    (reset! down? false)
    (let [[reg ms] (sync/subscribe reg0 :s sub)
          c (reduce sync/receive (sync/client {:replica (replica "c")}) ms)]
      (is (= ["one" "two"] (titles c)))
      (testing
        "a change while it is down: :unavailable instead of a push, and
                a snapshot when the client subscribes again"
        (reset! down? true)
        (swap! db assoc-in [1 :title] "ONE")
        (let [[reg ms] (sync/notify reg {:changes [['?_ :posts]]})
              c (reduce sync/receive c ms)
              _ (is (= [[:error :unavailable]] (types ms)))
              _ (is (= ["one" "two"] (titles c))
                    "the client keeps what it holds")
              _ (is (= [] (second (sync/notify reg {:changes [['?_ :posts]]})))
                    "told once")
              [_ ms] (again reg c)
              _ (is (= [[:error :unavailable]] (types ms)) "still down")
              _ (reset! down? false)
              [reg ms] (again reg c)
              c (reduce sync/receive c ms)]
          (is (= [:snapshot] (map :type ms)) "no resume: it missed a push")
          (is (= ["ONE" "two"] (titles c)))
          (testing
            "a change proposed while it is down: :unavailable, not :forbidden"
            (reset! down? true)
            (is (= :unavailable (proposal-error reg :s edit)))
            (reset! down? false)
            (is (nil? (proposal-error reg :s edit))))
          (testing
            "resuming while it is down: :unavailable, and the client keeps its data"
            (let [reg (subscription/detach reg :s 0)
                  _ (reset! down? true)
                  [reg ms] (again reg c)
                  c (reduce sync/receive c ms)]
              (is (= [[:error :unavailable]] (types ms)))
              (is (= ["ONE" "two"] (titles c)))
              (reset! down? false)
              (let [[_ ms] (again reg c)
                    c (reduce sync/receive c ms)]
                (is (= [:snapshot] (map :type ms)))
                (is (= ["ONE" "two"] (titles c))))))
          (testing "a resync while it is down: :unavailable"
            (reset! down? true)
            (is (= [[:error :unavailable]]
                   (types (second (sync/resync reg :s)))))))))
    (testing
      "a client that does not retry is told nothing, so it keeps what it
              holds, pending changes included, and is caught up once it is back"
      (reset! down? false)
      (let [old (dissoc sub :retry)
            [reg _] (sync/subscribe reg0 :s old)
            _ (reset! down? true)
            [reg ms] (sync/notify reg {:changes [['?_ :posts]]})
            _ (swap! db assoc-in [2 :title] "Two")
            [reg ms2] (sync/notify reg {:changes [['?_ :posts]]})]
        (is (= [] ms ms2))
        (is (= [] (second (sync/resync reg :s))))
        (is (= []
               (second (sync/reject reg
                                    {:sub :s :change-id :x}
                                    {:type :unavailable :message "down"}))))
        (is (= [:reject]
               (map :type
                 (second (sync/reject reg
                                      {:sub :s :change-id :x}
                                      {:type :forbidden :message "no"})))))
        (is (= [] (second (sync/notify reg))) "still down")
        (reset! down? false)
        (let [[reg ms] (sync/notify reg)]
          (is (= [:snapshot] (map :type ms)))
          (is (= [] (second (sync/notify reg))) "once"))
        (testing "and a first subscribe while down is answered once it is back"
          (reset! down? true)
          (let [[reg ms] (sync/subscribe reg0 :s old)]
            (is (= [] ms))
            (reset! down? false)
            (is (= [:snapshot] (map :type (second (sync/notify reg)))))))))
    (testing
      "a change outside the read-set is :forbidden, even while it is down"
      (reset! down? false)
      (let [[reg _] (sync/subscribe reg0
                                    :one
                                    (assoc sub
                                      :pattern '{:posts {{:post/id 1} ?p}}))]
        (reset! down? true)
        (is (= :forbidden (proposal-error reg :one edit)))
        (is (= :unavailable
               (proposal-error reg
                               :one
                               {[:posts {:post/id 1} :title] (cell "x")})))))
    (testing
      "a detached subscription is not caught up: its digest is checked when it resumes"
      (reset! down? false)
      (let [[reg _] (sync/subscribe reg0 :s (dissoc sub :retry))
            _ (reset! down? true)
            _ (swap! db assoc-in [2 :title] "deux")
            [reg _] (sync/notify reg {:changes [['?_ :posts]]})
            reg (subscription/detach reg :s 0)]
        (reset! down? false)
        (is (= [] (second (sync/notify reg))))))
    (testing
      "a lazy tree that fails when read: :unavailable, and only for
              its subscriber, whose failure stops no one else's push"
      (reset! down? false)
      (let [read-down? (atom false)
            lazy (fn []
                   {:member {:posts (lookup-coll
                                      #(if @read-down?
                                         (throw (ex-info "db down" {}))
                                         (sort-by :post/id (vals @db))))}})
            [reg _] (sync/subscribe reg0 :ok sub)
            [reg _] (sync/subscribe reg :lazy (assoc sub :data lazy))
            _ (reset! read-down? true)
            _ (swap! db assoc-in [1 :title] "uno")
            [reg ms] (sync/notify reg {:changes [['?_ :posts]]})]
        (is (= #{[:push :ok] [:error :lazy]} (set (map (juxt :type :sub) ms))))
        (is (= :unavailable (proposal-error reg :lazy edit)))
        (is (= [[:error :unavailable]]
               (types (second
                        (sync/subscribe reg :lazy2 (assoc sub :data lazy))))))))
    (testing "a :view subscription while it is down: :unavailable"
      (reset! down? true)
      (is (= [[:error :unavailable]]
             (types (second (sync/subscribe reg0
                                            :v
                                            {:pattern '{:member {:posts ?all}}
                                             :data tree}))))))))

(deftest exception-in-match-test
  (testing "the hook gets what a match throws, with the subscription, and the client a fixed text"
    (let [reports (atom [])
          boom    (fn [_] (throw (ex-info "boom" {})))
          reg     (sync/registry {:replica        (replica "server")
                                  :resolve        (constantly boom)
                                  :on-unavailable (fn [e ctx] (swap! reports conj [(ex-message e) ctx]))})
          sub     {:pattern '{:a (?a :when bad?)} :data {:a 1}}]
      (is (= {:type :exception :message "Internal server error"}
             (-> (sync/subscribe reg :v sub) second first :error)))
      (sync/subscribe reg :r (assoc sub :mode :replica))
      (is (= [["boom" {:sub :v}] ["boom" {:sub :r}]] @reports)))))

(deftest unavailable-source-test
  ;; issue #52: a registry :source that cannot be read stops no notify; the
  ;; canonical state waits there, and so do its readers, until it can be read
  (let [db (atom {1 {:post/id 1 :title "one"} 2 {:post/id 2 :title "two"}})
        down? (atom false)
        ;; lazy, as a database-backed source is: it fails when read
        posts (lookup-coll #(if @down?
                              (throw (ex-info "source down" {}))
                              (sort-by :post/id (vals @db))))
        tree {:member {:posts (lookup-coll #(sort-by :post/id (vals @db)))}}
        reports (atom [])
        sub {:pattern '{:posts ?all}
             :mode :replica
             :scope [:member]
             :data tree
             :retry true}
        [reg _] (sync/subscribe (sync/registry {:replica (replica "server")
                                                :source {:posts posts}
                                                :history (sync/memory-history)
                                                :on-unavailable
                                                  (fn [e ctx]
                                                    (swap! reports conj
                                                      [(ex-message e) ctx]))})
                                :s
                                sub)
        ;; another subscriber watches: :s gets no push of its own change
        [reg ms] (sync/subscribe reg :o sub)
        c (reduce sync/receive (sync/client {:replica (replica "c")}) ms)
        titles (fn [c]
                 (map :title
                   (get-in (evaluation/run '{:posts ?all}
                                           (sync/replica-data c :o))
                           [:result 'all])))
        types (fn [ms] (mapv (juxt :type (comp :type :error)) ms))
        _ (reset! down? true)
        _ (swap! db assoc-in [1 :title] "ONE")
        [reg ms] (sync/notify reg {:changes [['?_ :posts]]})]
    (testing
      "a notify while it is down: nothing pushed, nothing thrown, reported"
      (is (= [] ms))
      (is (subscription/unread? reg))
      (is (= [["source down" {:source #{[:posts]}}]] (take 1 @reports))))
    (testing "while it is down: snapshots and changes are :unavailable"
      (is (= [[:error :unavailable]]
             (types (second (sync/subscribe reg :t sub)))))
      (is (= [[:error :unavailable]] (types (second (sync/resync reg :s)))))
      (is
        (= :unavailable
           (proposal-error reg :s {[:posts {:post/id 2} :title] (cell "TWO")})))
      (is (= [] (second (sync/notify reg {:changes []})))))
    (testing
      "back, but not read again yet: a change is still :unavailable, as
              the canonical state it is checked against is behind"
      (reset! down? false)
      (is (= :unavailable
             (proposal-error reg
                             :s
                             {[:posts {:post/id 2} :title] (cell "TWO")}))))
    (let [[reg ms] (sync/notify reg {:changes []})
          c (reduce sync/receive c ms)]
      (testing
        "read again: pushed, with no origin, as no change of this caused it"
        (is (= #{:s :o} (set (map :sub ms))))
        (is (every? (comp nil? :origin) ms))
        (is (= ["ONE" "two"] (titles c)))
        (is (not (subscription/unread? reg))))
      (testing
        "a commit while it is down is acked, and what it read is read again"
        (let [p (:proposal (sync/propose reg
                                         :s
                                         {:change-id :c
                                          :delta {[:posts {:post/id 2} :title]
                                                    (cell "TWO")}}))
              ;; the accept fn saved it, then the source failed
              _ (swap! db assoc-in [2 :title] "TWO")
              _ (reset! down? true)
              [reg ms] (sync/commit reg p)
              c (reduce sync/receive c ms)]
          (is (= [:ack] (map :type (filter #(= :c (:change-id %)) ms))))
          (is (= ["ONE" "TWO"] (titles c)))
          (is (subscription/unread? reg))
          (reset! down? false)
          (let [[reg _] (sync/notify reg {:changes []})]
            (is (not (subscription/unread? reg)))
            (is (= [:snapshot]
                   (map :type (second (sync/subscribe reg :t sub)))))))))))

(deftest unreadable-source-path-test
  ;; #54 review: each path is read on its own, so one that always fails
  ;; holds back only its readers, and is dropped once no one reads it
  (let [posts (lookup-coll #(list {:post/id 1 :title "one"}))
        broken (lookup-coll #(throw (ex-info "no index" {})))
        sub (fn [k]
              {:pattern {k '?all}
               :mode :replica
               :scope [:member]
               :retry true
               :data {:member {:posts posts :broken posts}}})
        reads (atom 0)
        reg (sync/registry {:replica (replica "server")
                            :source {:posts posts :broken broken}
                            :on-unavailable (fn [_ _] (swap! reads inc))})
        [reg ms] (sync/subscribe reg :bad (sub :broken))
        _ (is (= [[:error :unavailable]]
                 (mapv (juxt :type (comp :type :error)) ms)))
        [reg ms] (sync/subscribe reg :good (sub :posts))]
    (testing "a subscription reading elsewhere is not held back"
      (is (= [:snapshot] (map :type ms)))
      (is (nil? (proposal-error reg
                                :good
                                {[:posts {:post/id 1} :title] (cell "uno")}))))
    (testing
      "before a change, only the paths its subscription reads are read again"
      (is (= [false true]
             [(subscription/unread? reg :good)
              (subscription/unread? reg :bad)]))
      (let [n @reads]
        (sync/read-unread reg :good)
        (is (= n @reads) "the failing path is not read for :good")
        (sync/read-unread reg :bad)
        (is (= (inc n) @reads))))
    (testing "the failing path stays unread while someone reads it"
      (is (subscription/unread? (first (sync/notify reg {:changes []})))))
    (testing "and is dropped once no one does"
      (is (not (subscription/unread?
                 (first (sync/notify (subscription/unsubscribe reg :bad)
                                     {:changes []}))))))))

(deftest unread-origin-test
  ;; #54 review: what a commit reads from an earlier failure is not its own
  (let [notes    (atom {1 {:note/id 1 :text "a"}})
        down?    (atom false)
        posts    (lookup-coll #(list {:post/id 1 :title "one"}))
        note-c   (lookup-coll #(if @down? (throw (ex-info "down" {})) (vals @notes)))
        tree     {:member {:posts posts :notes note-c}}
        sub      (fn [k] {:pattern {k '?all} :mode :replica :scope [:member] :data tree :retry true})
        [reg _]  (sync/subscribe (sync/registry {:replica (replica "server") :source {:posts posts :notes note-c}
                                                 :on-unavailable (fn [_ _])})
                                 :p (sub :posts))
        [reg _]  (sync/subscribe reg :n (sub :notes))
        _        (reset! down? true)
        _        (swap! notes assoc-in [1 :text] "b")
        [reg _]  (sync/notify reg {:changes [['?_ :notes]]})
        _        (reset! down? false)
        p        (:proposal (sync/propose reg :p {:change-id :c :delta {[:posts {:post/id 1} :title] (cell "uno")}}))
        [_ ms]   (sync/commit reg p)
        note-push (first (filter #(= :n (:sub %)) ms))]
    (is (some? note-push))
    (is (nil? (:origin note-push)))))

;; later than the server's cells, as a client's clock is after seeing them
(defn- tomb [] {:deleted true :hlc [(+ 1000 (hlc/now-ms)) 0] :actor "m"})

(deftest delete-test
  ;; third review of PR #42: deleting an entity whose role hides a field
  (let [{:keys [reg]} (secured)]
    (testing "H: a member deletes a post it sees, though its role hides :secret"
      (let [{p :proposal e :error} (sync/propose reg :m {:change-id :c :delta {[:posts {:post/id 1}] (tomb)}})]
        (is (nil? e))
        (is (= ::gone (get (:posts (:after p)) {:post/id 1} ::gone)))
        (is (= [[:posts {:post/id 1}]] (:removed p)))))
    (testing "but not one it does not see"
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 42}] (tomb)}))))
    (testing "and a field it does not see stays out of reach"
      (is (= :forbidden (proposal-error reg :m {[:posts {:post/id 1} :secret] (tomb)})))))
  (testing "a client's delete is one entity tombstone, and leaves no ghost"
    (let [{:keys [reg]} (secured)
          [reg msgs] (sync/resync reg :m)
          c     (replica "m")
          base  (sync/merge-delta c (sync/empty-state c) (:delta (first msgs)))
          delta (sync/local-delta c base (update (sync/as-data c base) :posts assoc {:post/id 1} nil))
          p     (:proposal (sync/propose reg :m {:change-id :d :delta delta}))]
      (is (= [[:posts {:post/id 1}]] (keys delta)))
      (is (= ::gone (get (:posts (:after p)) {:post/id 1} ::gone)))))
  (testing "K: an entity tombstone removes the entity when nothing is hidden too"
    (let [db      (atom {1 {:post/id 1 :title "one"}})
          all     (lookup-coll #(vals @db))
          [reg _] (sync/subscribe (sync/registry {:replica (replica "server") :source {:posts all}})
                                  :m {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                      :data {:member {:posts all}}})
          p       (:proposal (sync/propose reg :m {:change-id :c :delta {[:posts {:post/id 1}] (tomb)}}))]
      (is (= [[:posts {:post/id 1}]] (:paths p) (:removed p)))))
  (testing "an entity takes attribute cells or a tombstone, not a value"
    (let [{:keys [reg]} (secured)]
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 1}] (cell "x")}))))))

(deftest query-read-write-test
  ;; a read by query covers an existing entity only if it matched before
  ;; the change: a client cannot pull another entity into its read-set
  (let [db      {1 {:post/id 1 :author "bob"} 2 {:post/id 2 :author "ann"}}
        posts   (lookup-coll #(sort-by :post/id (vals db)))
        [reg _] (sync/subscribe (sync/registry {:replica (replica "server") :source {:posts posts}})
                                :b {:pattern '{:posts {{:author "bob"} ?p}} :mode :replica :scope [:member]
                                    :data {:member {:posts posts}}})
        ;; another subscriber reads every post, so the canonical state has post 2
        [reg _] (sync/subscribe reg :all {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                          :data {:member {:posts posts}}})]
    (is (nil? (proposal-error reg :b {[:posts {:post/id 1} :title] (cell "mine")})))
    (is (= :forbidden (proposal-error reg :b {[:posts {:post/id 2} :author] (cell "bob")})))))

(deftest write-paths-test
  (let [{:keys [reg]} (secured)]
    (testing "a ?_ segment is not a wildcard in a change"
      (is (= :invalid-delta (proposal-error reg :one {['?_ :title] (cell "x")}))))
    (testing "a cell above the read-set is refused, e.g. one replacing the whole collection"
      (is (#{:forbidden :invalid-delta} (proposal-error reg :one {[:posts] (cell [])}))))
    (testing "an entity is addressed by its id query only"
      (is (= :invalid-delta (proposal-error reg :one {[:posts {:post/title "one"} :title] (cell "x")}))))
    (testing "outside the read-set"
      (is (= :forbidden (proposal-error reg :one {[:posts {:post/id 7} :title] (cell "x")}))))))

(deftest delta-validation-test
  (let [{:keys [reg]} (secured)
        now (hlc/now-ms)]
    (testing "malformed cells are refused as data, not thrown"
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 1} :title] {:value "x" :hlc "soon" :actor "m"}})))
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 1} :title] {:hlc [now 0] :actor "m"}})))
      (is (= :invalid-delta (proposal-error reg :m [[:posts] 1]))))
    (testing "a value cell holds a leaf, not a map of attributes"
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 7}] (cell {:title "x"})}))))
    (testing "one actor per change"
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 1} :title] (cell "x" "a")
                                                    [:posts {:post/id 7} :title] (cell "y" "b")}))))
    (testing "a counter or set entry only for that actor"
      (is (= :invalid-delta (proposal-error reg :m {[:posts {:post/id 1} :likes]
                                                    {:counter {"other" {:p 1000000 :n 0}} :hlc [now 0] :actor "m"}}))))
    (testing "clock drift is refused by default"
      (is (= :clock-drift (proposal-error reg :m {[:posts {:post/id 1} :title]
                                                  {:value "x" :hlc [(+ now 3600000) 0] :actor "m"}}))))))

(deftest realize-test
  (let [u        #uuid "00000000-0000-0000-0000-000000000001"
        posts    (lookup-coll (constantly [{:post/id 1 :at u}]))
        [_ ms]   (sync/subscribe (sync/registry {:replica (replica "server") :source {:posts posts}
                                                 :realize #(if (uuid? %) (str %) %)})
                                 :s {:pattern '{:posts ?all} :mode :replica :scope [:member]
                                     :data {:member {:posts posts}}})
        c        (reduce sync/receive (sync/client {:replica (replica "c")}) ms)]
    (testing "a value changed by :realize reaches the replica"
      (is (= (str u) (get-in (sync/replica-data c :s) [:posts {:post/id 1} :at]))))))

(deftest vector-trees-test
  (let [posts [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]
        [_ ms] (sync/subscribe (sync/registry {:replica (replica "server")
                                               :source {:posts posts}})
                               :s
                               {:pattern '{:posts ?all}
                                :mode :replica
                                :scope [:member]
                                :data {:member {:posts posts}}})
        c (reduce sync/receive (sync/client {:replica (replica "c")}) ms)]
    (testing "plain vectors as source and tree"
      (is (= ["one" "two"] (map :title (:posts (sync/replica-data c :s))))))
    (is (= "two"
           (path/get-path {:posts posts} [:posts {:post/id 2} :title] nil)))))

(deftest tombstone-test
  (let [{:keys [db reg]} (secured)]
    (testing "deleting an entity the subscriber never saw sends it nothing"
      (swap! db dissoc 42)
      (let [[_ ms] (sync/notify reg {:changes [['?_ :posts]]})]
        (is (not-any? #(= :m (:sub %)) ms))))
    (testing "deleting one it saw sends the tombstone"
      (swap! db dissoc 1)
      (let [[_ ms] (sync/notify reg {:changes [['?_ :posts]]})
            paths  (set (mapcat (comp keys :delta) (filter #(= :m (:sub %)) ms)))]
        ;; one tombstone, on the entity
        (is (= #{[:posts {:post/id 1}]} paths))
        (is (not-any? #(= {:post/id 42} (second %)) paths))))))

(deftest replica-subscription-checks-test
  (testing "an invalid pattern is refused for :replica too"
    (let [[reg ms] (sync/subscribe
                     (sync/registry {:replica (replica "server") :source {}})
                     :bad
                     {:pattern '{:a (? :nope)} :mode :replica :data {}})]
      (is (= :invalid-pattern
             (-> ms
                 first
                 :error
                 :type)))
      (is (= #{} (subscription/subscriptions reg)))))
  (testing "a replica push clears an earlier error"
    (let [c (-> (sync/client {:replica (replica "c")})
                (sync/receive
                  {:type :snapshot :sub :s :mode :replica :version 1 :delta {}})
                (sync/receive {:type :error :sub :s :error {:type :x}})
                (sync/receive
                  {:type :push :sub :s :base 1 :version 2 :delta {}}))]
      (is (nil? (:error (client-view/view c :s)))))))

(deftest bad-message-test
  ;; malformed fields are refused as data, not thrown on
  (let [reg (sync/registry {:source {:a 1}})
        err (fn [msg] (-> (sync/handle reg msg {:data {:a 1}}) second first :error :type))]
    (is (= :bad-message (err {:type :subscribe :sub :s :pattern '{:a ?a} :scope 5})))
    (is (= :bad-message (err {:type :subscribe :sub :s :pattern '{:a ?a} :mode :other})))
    (is (= :bad-message (err {:type :subscribe :sub :s :pattern '{:a ?a} :version "1"})))
    (is (= :bad-message (err {:type :subscribe :sub :s})))
    (is (= :unknown-message (err {:type :what :sub :s})))
    (is (= :snapshot (-> (sync/handle reg {:type :subscribe :sub :s :pattern '{:a ?a}} {:data {:a 1}})
                         second first :type)))))

(deftest memory-store-test
  (let [s (store/memory-store)]
    (is (= {:result :k} (callback-result sync/save-item s :k {:v 1})))
    (is (= {:result {:v 1}} (callback-result sync/load-item s :k)))
    (is (= {:result #{:k}} (callback-result sync/item-keys s)))
    (is (= {:result :k} (callback-result sync/remove-item s :k)))
    (is (= {:result nil} (callback-result sync/load-item s :k)))))
