(ns sg.flybot.lasagna.sync.visibility
  "What a subscriber's own data tree shows, and what it may therefore change.

   A subscriber's tree is its authorization: what the tree hides is neither
   sent to the subscriber nor overwritten by it. A `shown` fn, of
   `[path not-found]`, answers the plain value a tree shows at a path
   (`shown-by`; `tree-shown` and `shown-for` for trees whose reads may fail).
   `write-allowed?` applies the rule for reads to writes, by comparing what
   the subscriber's tree shows with what the unrestricted source has.

   It knows nothing of registries, replicas or messages: trees, scopes and
   paths come in as arguments, and it only reads them. A tree that cannot be
   read throws as `sg.flybot.lasagna.sync.evaluation/from-tree` does."
  (:require [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.value :as value]))

(defn shown-by
  "A `shown` fn for `restrict`: the value `tree` shows at a path, as plain
   data, with `realize` applied (default `identity`). It also takes a third
   argument, a fn of `[realize value]` that answers for the value found, in
   place of `evaluation/plain`."
  ([tree] (shown-by tree identity))
  ([tree realize]
   (fn shown
     ([path not-found] (shown path not-found evaluation/plain))
     ([path not-found answer]
      (let [v (path/get-path tree path :sg.flybot.lasagna.sync/absent)]
        (if (= :sg.flybot.lasagna.sync/absent v)
          not-found
          (answer realize v)))))))

(def ^:private write-checks
  "How many times `write-allowed?` checks a path whose source keeps moving
   under it."
  5)

(defn ^:no-doc scoped
  "A subscriber's tree under its scope."
  [{:keys [data scope]}]
  (evaluation/from-tree #(path/get-path (evaluation/data-of data) scope nil)))

(defn ^:no-doc tree-shown
  "The `shown` fn of `tree`, a subscriber's scoped tree or the source. Its
   reads are the tree's: a failure in them is the tree's (see
   `from-tree`). It takes the same arguments as that of `shown-by`."
  [opts tree]
  (let [shown (shown-by tree (or (:realize opts) identity))]
    (fn
      ([path not-found] (evaluation/from-tree #(shown path not-found)))
      ([path not-found answer]
       (evaluation/from-tree #(shown path not-found answer))))))

(defn ^:no-doc shown-for
  "The `shown` fn of a subscription's scoped tree."
  [opts sub]
  (tree-shown opts (scoped sub)))

(defn- node-and-plain
  "A value of a tree as a part to be judged: `:node`, with only `realize`
   applied, tells its kind, which `:plain`, its plain data, may not: a
   seqable entity object is a vector there."
  {:examples {[identity {:a 1}] {:node {:a 1} :plain {:a 1}}
              [identity nil] {:node nil :plain nil}
              [inc 1] {:node 2 :plain 2}}}
  [realize v]
  {:node (realize v) :plain (evaluation/plain realize v)})

(defn- host-array?
  "Is `x` an array of the platform, e.g. of bytes?"
  {:examples {[nil] false ["s"] false [[1]] false}}
  [x]
  #?(:clj (boolean (some-> ^Class (class x)
                           .isArray))
     :cljs (boolean (or (array? x) (js/ArrayBuffer.isView x)))))

(defn- leaf?
  "Is the node `x` a plain leaf: nil or a scalar, neither a lookup nor a
   collection? An array is one value, so it is a leaf too."
  {:examples {[nil] true
              [false] true
              [0] true
              [""] true
              [:k] true
              [{}] false
              [[]] false
              [#{}] false}}
  [x]
  (or (nil? x)
      (string? x)
      (host-array? x)
      (not (or (coll? x)
               #?(:clj (instance? clojure.lang.ILookup x)
                  :cljs (satisfies? ILookup x))
               (seqable? x)))))

(defn- nil-beside-collection?
  "Is one of the nodes `a` and `b` nil and the other a list or an opaque
   lookup, which may be a collection of entities? A plain map is not."
  {:examples {[nil [1]] true
              [[] nil] true
              [nil {:a 1}] false
              [nil nil] false
              [nil "s"] false
              ["s" [1]] false}}
  [a b]
  (let [collection? #(not (or (leaf? %) (map? %)))]
    (or (and (nil? a) (collection? b)) (and (nil? b) (collection? a)))))

(defn- list-or-set?
  "Is `x` a list or a set, of Clojure or, on the JVM, a `java.util.List` or
   `java.util.Set`? Only its kind is asked, so nothing in it is read."
  {:examples {[[]] true
              ['(1)] true
              [#{:a}] true
              [{}] false
              ["s"] false
              [nil] false
              [#?(:clj (java.util.ArrayList. [:b])
                  :cljs [:b])]
                true
              [#?(:clj (java.util.HashSet. [:b])
                  :cljs #{:b})]
                true
              [#?(:clj (java.util.HashMap. {:k 1})
                  :cljs {:k 1})]
                false}}
  [x]
  (or (sequential? x)
      (set? x)
      #?(:clj (or (instance? java.util.List x) (instance? java.util.Set x))
         :cljs false)))

(defn- must-match?
  "Must the nodes `a` and `b`, what the source has and what the tree shows
   at one part, be the same value for something new at `segment` below it?
   A leaf must. A list or set (see `list-or-set?`) must when it is entered by
   index or element, not when a query addresses an entity in it. Maps and
   opaque lookups need not, whatever they hold."
  {:examples {[:x "s" "***"] true
              [:x {:a 1} nil] true
              [:x {:a 1} {}] false
              [5 [:a :b] []] true
              [:x #{:a} {}] true
              [{:id 9} [{:id 1} {:id 2}] [{:id 1}]] false
              [{:id 9} [{:id 1}] nil] false
              [{:id 9} [{:id 1}] "***"] true
              [{:id 9} {:a 1} nil] true}}
  [segment a b]
  (if (map? segment)
    (and (or (leaf? a) (leaf? b)) (not (nil-beside-collection? a b)))
    (boolean (some #(or (leaf? %) (list-or-set? %)) [a b]))))

(defn- as-clojure
  "The plain data `x` with every Java list, set and map in it, at any depth,
   as the Clojure one with the same contents. In ClojureScript, `x` itself."
  {:examples {[nil] nil
              ["s"] "s"
              [{:a [1 #{2}]}] {:a [1 #{2}]}
              [#?(:clj (java.util.ArrayList.)
                  :cljs [])]
                []
              [#{#?(:clj (java.util.ArrayList. [1])
                    :cljs [1])}]
                #{[1]}
              [{:a #?(:clj (java.util.HashSet. [(java.util.HashMap. {:k 1})])
                      :cljs #{{:k 1}})}]
                {:a #{{:k 1}}}}}
  [x]
  #?(:clj (cond (record? x) x
                (instance? java.util.Map x)
                  (into {} (map (fn [[k v]] [(as-clojure k) (as-clojure v)])) x)
                (instance? java.util.Set x) (into #{} (map as-clojure) x)
                (instance? java.util.List x) (mapv as-clojure x)
                :else x)
     :cljs x))

(defn- alike?
  "Are the plain data `a` and `b`, of the source and of a tree, the same
   value, where a Java collection equals a Clojure one with the same
   contents, at any depth?"
  {:examples {[[:a] [:a]] true
              [[:a :b] []] false
              [[:a] #{:a}] false
              [nil []] false
              [#?(:clj (java.util.ArrayList. [:b :c])
                  :cljs [:b :c]) [:b :c]]
                true
              [#?(:clj (java.util.ArrayList. [:b :c])
                  :cljs [:b :c])
               #?(:clj (java.util.ArrayList.)
                  :cljs [])]
                false
              [#?(:clj (java.util.ArrayList. [:b])
                  :cljs [:b])
               #?(:clj (java.util.HashSet. [:b])
                  :cljs #{:b})]
                false
              [#?(:clj (java.util.HashSet. [(java.util.ArrayList. [1])])
                  :cljs #{[1]}) #{[1]}]
                true
              [#?(:clj (java.util.ArrayList. [(byte-array [1])])
                  :cljs [[2]])
               #?(:clj (java.util.ArrayList. [(byte-array [1])])
                  :cljs [[2]])]
                true}}
  [a b]
  (or (value/same-value? a b)
      (value/same-value? (as-clojure a) (as-clojure b))))

(defn- takes-new?
  "May something new go in at `segment` below a part, of which the source
   has `has` and the tree shows `shows` (see `node-and-plain`)?"
  {:examples {[:x {:node "s" :plain "s"} {:node "***" :plain "***"}] false
              [:x {:node "s" :plain "s"} {:node nil :plain nil}] false
              [:x {:node nil :plain nil} {:node "***" :plain "***"}] false
              [:x {:node "s" :plain "s"} {:node "s" :plain "s"}] true
              [:x {:node {:k "k"} :plain {:k "k"}}
               {:node {:k "***"} :plain {:k "***"}}]
                true
              [5 {:node [1 2] :plain [1 2]} {:node [1] :plain [1]}] false
              [{:id 9} {:node [1 2] :plain [1 2]} {:node [1] :plain [1]}] true}}
  [segment has shows]
  (or (not (must-match? segment (:node has) (:node shows)))
      (alike? (:plain has) (:plain shows))))

(defn- new-allowed?
  "`write-allowed?`'s rule where the source has nothing at `path`, for
   `deepest`, the part above it that the source has (see `deepest-part`)."
  {:examples
     {[(shown-by {:a "***"}) [:a :x :y] {:path [:a] :node "s" :plain "s"}] false
      [(shown-by {}) [:a :x] {:path [:a] :node nil :plain nil}] false
      [(shown-by {:a {:k "***"}}) [:a :x]
       {:path [:a] :node {:k "k"} :plain {:k "k"}}]
        true
      [(shown-by {}) [:a] nil] true}}
  [shown path deepest]
  (or (nil? deepest)
      (let [part (shown (:path deepest)
                        :sg.flybot.lasagna.sync/absent
                        node-and-plain)]
        (and (not= :sg.flybot.lasagna.sync/absent part)
             (takes-new? (nth path (count (:path deepest))) deepest part)))))

(defn- value-allowed?
  "`write-allowed?`'s rule where the source has a value, `v`, at `path`."
  {:examples {[(shown-by {:a 1}) {} [:a] 1] true
              [(shown-by {:a "***"}) {} [:a] "s"] false
              [(shown-by {:posts [{:id 1 :s "***"}]}) {:posts []}
               [:posts {:id 1}] {:id 1 :s "s"}]
                true
              [(shown-by {:posts [{:id 1 :s "***"}]}) {:posts [{:id 1}]}
               [:posts {:id 1}] {:id 1 :s "s"}]
                false}}
  [shown after path v]
  (let [s (shown path :sg.flybot.lasagna.sync/absent)]
    (or (alike? v s)
        ;; the delete exception. A path ending in a query is taken to
        ;; be an entity; sync does not know the replica's collections.
        ;; That is safe because the entity must be gone from `after`:
        ;; a tombstone that removes nothing (stamped in the past, in an
        ;; undeclared collection, or followed by a re-create) leaves
        ;; it there, and the strict rule above applies
        (and (map? (peek path))
             (map? s)
             (= :sg.flybot.lasagna.sync/absent
                (path/get-path after path :sg.flybot.lasagna.sync/absent))))))

(defn- allowed-at?
  "`write-allowed?`'s rule, for what `source-at` answered for `path`."
  [shown after path {:keys [value deepest]}]
  (if (= :sg.flybot.lasagna.sync/absent value)
    (new-allowed? shown path deepest)
    (value-allowed? shown after path value)))

(defn- deepest-part
  "The deepest part above `path` that `source` has, as `node-and-plain`
   with its `:path`; nil when that is the root, which is not read."
  {:examples {[(shown-by {:a {:b "s"}}) [:a :b :x :y]]
                {:path [:a :b] :node "s" :plain "s"}
              [(shown-by {:a nil}) [:a :x]] {:path [:a] :node nil :plain nil}
              [(shown-by {}) [:a :x]] nil
              [(shown-by {}) [:a]] nil}}
  [source path]
  (loop [p (pop (vec path))]
    (when (seq p)
      (let [part (source p :sg.flybot.lasagna.sync/absent node-and-plain)]
        (if (= :sg.flybot.lasagna.sync/absent part)
          (recur (pop p))
          (assoc part :path p))))))

(defn- source-at
  "What `source` has for a write at `path`: its `:value` there and, when
   that is absent, the `:deepest` part above it (see `deepest-part`)."
  {:examples {[(shown-by {:a 1}) [:a]] {:value 1}
              [(shown-by {:a "s"}) [:a :x]]
                {:value :sg.flybot.lasagna.sync/absent
                 :deepest {:path [:a] :node "s" :plain "s"}}
              [(shown-by {}) [:a]] {:value :sg.flybot.lasagna.sync/absent
                                    :deepest nil}}}
  [source path]
  (let [v (source path :sg.flybot.lasagna.sync/absent)]
    (cond-> {:value v}
      (= :sg.flybot.lasagna.sync/absent v) (assoc :deepest
                                             (deepest-part source path)))))

(defn- moved?
  "Did the source change between two reads by `source-at`, at the path or
   at the deepest part above it, or in the lists that `with-lists` added?"
  {:examples {[{:value 1} {:value 1}] false
              [{:value 1} {:value 2}] true
              [{:value :none :deepest {:path [:a] :plain "s"}}
               {:value :none :deepest {:path [:a] :plain "s"}}]
                false
              [{:value :none :deepest {:path [:a] :plain "s"}}
               {:value :none :deepest {:path [:a] :plain "t"}}]
                true
              [{:value :none :deepest {:path [:a] :plain nil}}
               {:value :none :deepest nil}]
                true}}
  [was now]
  (let [compared (fn [{:keys [value deepest lists]}] [value (:path deepest)
                                                      (:plain deepest) lists])]
    (not (value/same-value? (compared was) (compared now)))))

(defn- list-entered?
  "Does `segment` go by index or element into `v`, a value of a tree: a
   string, list or set (see `list-or-set?`), and no query? Maps, other
   objects that answer lookups and lists entered by a query are not judged as
   a whole. Only the kind of `v` is asked, so nothing in it is read."
  {:examples {[0 ["a"]] true
              [0 "a"] true
              [0 '(1)] true
              [:a #{:a}] true
              [:a {:a 1}] false
              [0 {0 1}] false
              [{:id 1} [{:id 1}]] false
              [0 nil] false}}
  [segment v]
  (and (not (map? segment)) (or (string? v) (list-or-set? v))))

(defn- parts-above
  "The paths of the parts strictly above the deepest part of `path` that the
   source has, without the root, for what `source-at` answered for `path`.
   That deepest part is `path` itself where the source has a value there."
  {:examples {[[:a 0 :b] {:value 1}] [[:a] [:a 0]]
              [[:a 0 :b :c]
               {:value :sg.flybot.lasagna.sync/absent :deepest {:path [:a 0]}}]
                [[:a]]
              [[:a :b] {:value :sg.flybot.lasagna.sync/absent :deepest nil}] []
              [[:a] {:value 1}] []}}
  [path {:keys [value deepest]}]
  (let [p (vec
            (if (= :sg.flybot.lasagna.sync/absent value) (:path deepest) path))]
    (mapv #(subvec p 0 %) (range 1 (count p)))))

(defn- opened
  "The value `v` of a tree, opened by `realize`, as its kind is judged; `v`
   itself when it cannot be opened, whatever is thrown, since a lookup may
   answer below it all the same. Nothing in the opened value is realized."
  {:examples {[identity [1]] [1]
              [force (delay ["a"])] ["a"]
              [force (delay nil)] nil
              [(fn [_] (throw (ex-info "cannot be opened" {}))) {:a 1}] {:a 1}
              [(fn [_]
                 (throw (#?(:clj AssertionError.
                            :cljs js/Error.)
                         "cannot be opened"))) {:a 1}]
                {:a 1}}}
  [realize v]
  (try (realize v)
       (catch #?(:clj Throwable
                 :cljs :default)
         _
         v)))

(defn- opened-list-entered?
  "Does `segment` go by index or element into what `realize` opens `v` to
   (see `list-entered?` and `opened`)? For a query `v` is not opened."
  {:examples {[identity 0 ["a"]] true
              [force 0 (delay ["a"])] true
              [force 0 (delay "a")] true
              [force :a (delay #{:a})] true
              [force :a (delay {:a 1})] false
              [force {:id 1} (delay [{:id 1}])] false
              [identity 0 nil] false
              [(fn [_] (throw (ex-info "cannot be opened" {}))) :a {:a 1}]
                false}}
  [realize segment v]
  (and (not (map? segment)) (list-entered? segment (opened realize v))))

(defn- with-lists
  "`at`, what `source-at` answered for `path`, with `:lists`: each string,
   list or set of `source` that `path` enters by index or element above the
   deepest existing part, as its `:path` and `:plain` data. What counts is
   the kind of the opened value, not of its holder (see
   `opened-list-entered?`). Of the other parts only the kind is looked at."
  {:examples {[(shown-by {:a ["x"]}) [:a 0] {:value "x"}]
                {:value "x" :lists [{:path [:a] :plain ["x"]}]}
              [(shown-by {:m {:a ["x"]}}) [:m :a 0] {:value "x"}]
                {:value "x" :lists [{:path [:m :a] :plain ["x"]}]}
              [(shown-by {:a [{:id 1}]}) [:a {:id 1}] {:value {:id 1}}]
                {:value {:id 1} :lists []}}}
  [source path at]
  (let [as-list
          (fn [part]
            (source
              part
              nil
              (fn [realize v]
                (when (opened-list-entered? realize (nth path (count part)) v)
                  {:path part :plain (evaluation/plain realize v)}))))]
    (assoc at :lists (into [] (keep as-list) (parts-above path at)))))

(defn- source-again
  "What `source` has for a write at `path` now, read as far as it was for
   `was`: with its `:lists` (see `with-lists`) only if `was` has them."
  {:examples {[(shown-by {:a ["y"]}) [:a 0] {:value "x" :lists []}]
                {:value "y" :lists [{:path [:a] :plain ["y"]}]}
              [(shown-by {:a ["y"]}) [:a 0] {:value "x"}] {:value "y"}}}
  [source path was]
  (cond->> (source-at source path) (:lists was) (with-lists source path)))

(defn- lists-shown?
  "Does the tree show each of `lists` (see `with-lists`) exactly as the
   source has it?"
  {:examples {[(shown-by {:a ["x"]}) [{:path [:a] :plain ["x"]}]] true
              [(shown-by {:a ["x" "***"]}) [{:path [:a] :plain ["x" "s"]}]]
                false
              [(shown-by {:a ["x"]}) [{:path [:a] :plain ["x" nil]}]] false
              [(shown-by {:a {0 "x"}}) [{:path [:a] :plain ["x"]}]] false
              [(shown-by {}) [{:path [:a] :plain []}]] false
              [(shown-by {}) []] true}}
  [shown lists]
  (every? (fn [{:keys [path plain]}]
            (alike? plain (shown path :sg.flybot.lasagna.sync/absent)))
          lists))

(defn ^:no-doc write-allowed?
  "May a subscriber change `path`? The rule for reads, applied to writes:
   where the unrestricted source has a value at `path`, the subscriber's
   tree must show exactly that value, so a write never replaces anything
   the tree hides or shows differently. Both are read now (`shown` and
   `source`, see `shown-by`), so they differ only where the role does,
   not because a concurrent change is not committed yet. They are read
   one after the other, though, and a change stored in between, e.g. by
   another subscriber's accept, would make them differ: so a refusal
   reads the source again, at `path` and at the parts above it that the
   rules below judged by, and when any is not what the check started
   from, checks again, up to `write-checks` times. One exception:
   an entity (a path ending in a query, e.g. `[:posts {:post/id 1}]`) the
   tree shows may be removed (`after` has nothing there) even if the tree
   hides some of its fields, since a delete reveals and writes nothing
   hidden; whether this subscriber may delete it is for the accept
   function.

   Where the source has nothing at `path` (a new entity or attribute), the
   deepest part of `path` it has, the entity or collection it goes in,
   decides, however far below it `path` goes. The tree must show that part,
   and not in place of it a mask, nil or another kind of value:
   - a leaf (nil or a scalar), on either side, must be the same on both
   - a list or set entered by index or element must be shown exactly
   - a map shown as a map will do, even if other fields in it are masked,
     and so will an opaque lookup, whatever it holds
   - a list or opaque lookup entered by a query, e.g. `{:post/id 9}`, will
     do even if the tree filters it, or has nil on one side. The query alone
     says so: sync does not know which collections are declared, so a
     filtered list that is not declared as one passes too
   What may be created is then for the accept function, e.g. through
   `wrap-mutable` collections in the subscriber's tree.

   In both cases, and for a removal too, a string, list or set of the source
   that `path` enters by index or element, anywhere above that value or
   deepest part, must be shown whole and exactly as the source has it, even
   when the addressed character, item or element is itself shown. Maps,
   other objects that answer lookups, and lists entered by a query are not
   judged so: a shown field in them may be written though its siblings are
   masked, left out or unreadable, and those siblings are not read.

   This holds equally when either tree holds the string, list or set behind
   a value that `realize` must open: what counts is the kind of the opened
   value, not of its holder. A holder above that value or deepest part that
   cannot be opened, whatever is thrown, is judged by its own kind.

   A `java.util.List` or `java.util.Set`, on either side, counts as a list
   or set in all of this, and a Java collection equals a Clojure one with
   the same contents."
  [shown source after path]
  (loop [n 1]
    (let [there (source-at source path)
          allowed? (allowed-at? shown after path there)
          at (cond->> there allowed? (with-lists source path))]
      (or (and allowed? (lists-shown? shown (:lists at)))
          (if (and (< n write-checks) (moved? at (source-again source path at)))
            (recur (inc n))
            false)))))

^:rct/test
(comment
  (= (let [db (atom {:a "old"})
           source (fn [& args] (apply (shown-by (deref db)) args))
           shown (fn [& args]
                   (reset! db {:a "new"})
                   (apply (shown-by (deref db)) args))]
       (write-allowed? shown source {:a {:x 1}} [:a :x]))
     true)
  ;=> true
)

^:rct/test
(comment
  (= (write-allowed? (shown-by {:tags ["a"]})
                     (shown-by {:tags ["a" nil]})
                     {:tags {0 "x"}}
                     [:tags 0])
     false)
  ;=> true
  (= (write-allowed? (shown-by {:tags {0 "a"}})
                     (shown-by {:tags ["a" "secret"]})
                     {:tags {0 "x"}}
                     [:tags 0])
     false)
  ;=> true
  (= (write-allowed? (shown-by {:tags ["a" "***"]})
                     (shown-by {:tags ["a" "secret"]})
                     {:tags {0 "x"}}
                     [:tags 0])
     false)
  ;=> true
)

^:rct/test
(comment
  (= (list-entered? :a (java.util.HashSet. [:a])) true)
  ;=> true
  (= (list-entered? 0 (java.util.ArrayList. ["a"])) true)
  ;=> true
  (= (must-match? :x (java.util.ArrayList. [:a :b]) (java.util.ArrayList.))
     true)
  ;=> true
)

^:rct/test
(comment
  (= (with-lists (shown-by {:a (delay ["x"])} force) [:a 0] {:value "x"})
     {:value "x" :lists [{:path [:a] :plain ["x"]}]})
  ;=> true
  (= (let [hold (fn [v]
                  (reify
                    clojure.lang.IDeref
                      (deref [_] v)
                    clojure.lang.ILookup
                      (valAt [_ k] (get v k))
                      (valAt [_ k nf] (get v k nf))))
           realize (fn [x] (if (instance? clojure.lang.IDeref x) (deref x) x))]
       (write-allowed? (shown-by {:name (hold "a*")} realize)
                       (shown-by {:name (hold "ab")} realize)
                       {}
                       [:name 0]))
     false)
  ;=> true
  (= (let [hold (fn [v]
                  (reify
                    clojure.lang.IDeref
                      (deref [_] v)
                    clojure.lang.ILookup
                      (valAt [_ k] (get v k))
                      (valAt [_ k nf] (get v k nf))))
           realize (fn [x] (if (instance? clojure.lang.IDeref x) (deref x) x))]
       (write-allowed? (shown-by {:tags (hold #{:a})} realize)
                       (shown-by {:tags (hold #{:a :secret})} realize)
                       {:tags #{}}
                       [:tags :a]))
     false)
  ;=> true
)
