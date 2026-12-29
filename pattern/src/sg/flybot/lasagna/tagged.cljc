(ns sg.flybot.lasagna.tagged
  "Values of types a format has no syntax for, as tagged literals.

   Handlers are keyed by tag, `{tag {:type t :write f :read g}}`. `tagged`
   replaces each value whose type is exactly a handler's `:type` by a tagged
   literal of the tag and what `:write` returns. What happens to a value
   that is neither handled nor plain data is the caller's choice: it passes
   a function that throws its own error, or nil to leave such values alone.

   Shared by the wire formats (`remote.format`) and sync's EDN
   (`sync.edn`), which own their text, bytes and errors."
  (:require clojure.walk))

(defn- by-type
  [handlers]
  (into {} (map (fn [[tag h]] [(:type h) (assoc h :tag tag)])) handlers))

(defn- plain?
  "Whether `v` is data every format writes as it is (collections are
   checked element by element)."
  [v]
  (or (nil? v)
      (boolean? v)
      (string? v)
      (char? v)
      (symbol? v)
      (keyword? v)
      (number? v)
      (uuid? v)
      (tagged-literal? v)
      #?(:clj (instance? java.util.Date v)
         :cljs (instance? js/Date v))
      (and (coll? v) (not (record? v)))))

(defn- type-name
  [v]
  #?(:clj (.getName (class v))
     :cljs (or (some-> v
                       type
                       .-name)
               (str (type v)))))

(defn- rebuilt
  "The sorted collection `coll` with `items` for its entries, given in its
   order. While its keys (or members) are the same, it keeps its comparator.
   Once some are replaced, that comparator may not apply to them, so they
   are ordered by the place they had, and never compared themselves."
  [coll items]
  (let [k (if (map? coll) key identity)
        ks (map k items)]
    (into (if (= (map k coll) ks)
            (empty coll)
            (let [place (zipmap ks (range))
                  by-place (fn [a b] (compare (place a) (place b)))]
              (with-meta (if (map? coll)
                           (sorted-map-by by-place)
                           (sorted-set-by by-place))
                (meta coll))))
          items)))

(defn ^:no-doc tagged
  "`x` with every value that has a handler replaced by a tagged literal of
   its tag and `:write` form, wherever it stands: also as a key of a sorted
   map or a member of a sorted set, or inside one. The entries of a sorted
   collection stay in the order its own comparator gave them; tagged
   literals are not compared. `refuse` is called with the type name of a
   value that is neither plain nor handled, and is to throw; when it is nil,
   such a value is left as it is."
  [x handlers refuse]
  (let [index (by-type handlers)
        replaced
          (fn [v]
            (if-let [{:keys [tag write]} (get index (type v))]
              (tagged-literal tag (write v))
              (if (or (nil? refuse) (plain? v)) v (refuse (type-name v)))))
        step (fn step [v]
               (let [v (replaced v)]
                 (if (sorted? v)
                   (rebuilt v (mapv step v))
                   (clojure.walk/walk step identity v))))]
    (step x)))

^:rct/test
(comment
  (= (let [u (fn [s] (java.net.URI. s))
           h {'net/uri {:type java.net.URI :write str}}]
       (pr-str (tagged (sorted-set (u "http://b") (u "http://a")) h nil)))
     "#{#net/uri \"http://a\" #net/uri \"http://b\"}")
  ;=> true
  (=
    (let [i (fn [s] (java.time.Instant/ofEpochSecond s))
          h {'time/instant {:type java.time.Instant :write str}}]
      (pr-str (tagged (sorted-map [1 (i 200)] :b [1 (i 100)] :a) h nil)))
    "{[1 #time/instant \"1970-01-01T00:01:40Z\"] :a, [1 #time/instant \"1970-01-01T00:03:20Z\"] :b}")
  ;=> true
  (=
    (let [i (fn [s] (java.time.Instant/ofEpochSecond s))
          h {'time/instant {:type java.time.Instant :write str}}]
      (pr-str (tagged (sorted-map-by (fn [a b] (compare b a))
                                     (i 100)
                                     :a
                                     (i 300)
                                     :c
                                     (i 200)
                                     :b)
                      h
                      nil)))
    "{#time/instant \"1970-01-01T00:05:00Z\" :c, #time/instant \"1970-01-01T00:03:20Z\" :b, #time/instant \"1970-01-01T00:01:40Z\" :a}")
  ;=> true
)
