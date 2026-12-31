(ns sg.flybot.lasagna.sync.value
  "When two pieces of plain data are the same value, in one process or across two.

   `same-value?` compares two values at hand: `=`, except that byte arrays compare by their bytes. `digest` stands for a value elsewhere: equal data gives equal digests on CLJ and CLJS, whatever the order of map and set entries, so two sides can compare what they hold without sending it.

   Pure functions of data. Knows nothing of subscriptions, replicas or messages."
  (:require [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.edn :as sync-edn]))

(defn- byte-array?
  "A `byte[]` on the JVM; an `Int8Array`, `Uint8Array` or
   `Uint8ClampedArray` in JavaScript. Other typed arrays are not."
  [x]
  #?(:clj (bytes? x)
     :cljs (or (instance? js/Uint8Array x)
               (instance? js/Int8Array x)
               (instance? js/Uint8ClampedArray x))))

#?(:cljs (defn- unsigned-bytes
           [x]
           (js/Uint8Array. (.-buffer x) (.-byteOffset x) (.-byteLength x))))

(defn- same-bytes?
  "Do byte arrays `a` and `b` hold the same bytes, signed or not?"
  [a b]
  #?(:clj (java.util.Arrays/equals ^bytes a ^bytes b)
     :cljs (and (= (.-length a) (.-length b))
                (loop [i 0]
                  (or (= i (.-length a))
                      (and (== (bit-and (aget a i) 0xff)
                               (bit-and (aget b i) 0xff))
                           (recur (inc i))))))))

(defn- holds-sorted?
  "Is `x` a sorted set or map, or does it hold one at any depth? Such a one
   looks things up by its comparator, which may throw for a value of another
   type, or find one that is not `=`."
  {:examples {[1] false
              [nil] false
              [{:a [#{1}] :b 2}] false
              [(sorted-set 1 2)] true
              [(sorted-map 1 2 3 4 5 6)] true
              [{:a [(sorted-set 1)]}] true
              [#{(sorted-set 1 2)}] true}}
  [x]
  (and (coll? x)
       (or (sorted? x)
           (reduce (fn [_ y] (if (holds-sorted? y) (reduced true) false))
             false
             x))))

(defn- unsorted
  "`x` with each sorted set and map in it, at any depth, as a hash one, so
   that `=` and lookups ask no comparator. `x` itself where it holds none."
  {:examples {[1] 1
              [(sorted-set 1 2)] #{1 2}
              [{:a [(sorted-set 1)]}] {:a [#{1}]}
              [{(sorted-set 1 2) (sorted-map 1 2)}] {#{1 2} {1 2}}
              [#{(sorted-set 1 2)}] #{#{1 2}}}}
  [x]
  (cond (not (holds-sorted? x)) x
        (record? x) (reduce-kv (fn [m k v] (assoc m k (unsorted v))) x x)
        (map? x)
          (reduce-kv (fn [m k v] (assoc m (unsorted k) (unsorted v))) {} x)
        (set? x) (into #{} (map unsorted) x)
        :else (mapv unsorted x)))

(defn- same-elements?
  "Sets `a` and `b`, of the same size: is each element of `a` the same
   value, by `same?`, as its own element of `b`? Elements one holds as the
   other does (`contains?`, never by a comparator: see `unsorted`) pair off
   at once; the rest, usually just byte arrays, are matched one by one,
   greedily, which is enough since sameness is an equivalence."
  {:examples {[= #{} #{}] true [= #{1 2} #{1 2}] true [= #{1 2} #{1 3}] false}}
  [same? a b]
  (let [a (unsorted a)
        b (unsorted b)
        xs (remove #(contains? b %) a)
        ys (filterv #(not (contains? a %)) b)]
    (and (= (count xs) (count ys))
         (loop [xs (seq xs)
                ys (transient ys)]
           (if (nil? xs)
             true
             (let [x (first xs)
                   n (count ys)
                   i (loop [i 0]
                       (cond (= i n) nil
                             (same? x (nth ys i)) i
                             :else (recur (inc i))))]
               ;; a match leaves by the last element taking its place
               (and (some? i)
                    (recur (next xs)
                           (pop! (assoc! ys i (nth ys (dec n))))))))))))

(defn- unsorted-keys
  "Map `m` as one whose keys are looked up without a comparator; its values
   stay as they are. `m` itself where that is so already."
  {:examples {[{}] {}
              [{:a 1}] {:a 1}
              [(sorted-map 1 :a 2 :b)] {1 :a 2 :b}
              [{(sorted-set 1 2) :a}] {#{1 2} :a}}}
  [m]
  (if (or (sorted? m) (holds-sorted? (keys m)))
    (reduce-kv (fn [acc k v] (assoc acc (unsorted k) v)) {} m)
    m))

(defn- same-entries?
  "Maps `a` and `b`, of the same size: does `b` have each key of `a`, with
   the same value by `same?`?"
  {:examples {[= {} {}] true
              [= {:a 1} {:a 1}] true
              [= {:a 1} {:a 2}] false
              [= {:a nil} {:b nil}] false
              [= {"x" 1} (sorted-map 1 1)] false
              [= {#{"a" "b"} 1} {(sorted-set 1 2) 1}] false}}
  [same? a b]
  (let [b (unsorted-keys b)]
    (reduce-kv (fn [_ k v]
                 (let [w (get b k :sg.flybot.lasagna.sync/absent)]
                   (if (and (not= :sg.flybot.lasagna.sync/absent w) (same? v w))
                     true
                     (reduced false))))
               true
               (unsorted-keys a))))

(defn- same-items?
  "Sequentials `a` and `b`, of the same size: is each item of `a` the same
   value, by `same?`, as the one at its place in `b`?"
  {:examples {[= [] []] true
              [= [1 2] [1 2]] true
              [= [1 2] [1 3]] false
              [= '(1 2 3) [1 2 3]] true}}
  [same? a b]
  (if (and (vector? a) (vector? b))
    (let [n (count a)]
      (loop [i 0]
        (or (= i n) (and (same? (nth a i) (nth b i)) (recur (inc i))))))
    (loop [xs (seq a)
           ys (seq b)]
      (or (nil? xs)
          (and (same? (first xs) (first ys)) (recur (next xs) (next ys)))))))

(defn- same-walk?
  "`same-value?` in one walk: `=` only where `a` and `b` are not both maps,
   both sets or both sequentials."
  [a b]
  (cond (identical? a b) true
        (byte-array? a) (and (byte-array? b) (same-bytes? a b))
        (and (map? a) (map? b)) (and (= (count a) (count b))
                                     (or (not (or (record? a) (record? b)))
                                         (= (type a) (type b)))
                                     (same-entries? same-walk? a b))
        (and (set? a) (set? b)) (and (= (count a) (count b))
                                     (same-elements? same-walk? a b))
        (and (sequential? a) (sequential? b)) (and (= (count a) (count b))
                                                   (same-items? same-walk? a b))
        ;; the other may be a set of the host, e.g. a java.util.Set
        (or (set? a) (set? b)) (= (unsorted a) (unsorted b))
        :else (= a b)))

(defn same-value?
  "Are `a` and `b` the same value? `=`, except that byte arrays (`byte[]`
   on the JVM; `Int8Array`, `Uint8Array` and `Uint8ClampedArray` in
   JavaScript), anywhere in a map, set or sequential, compare by their
   bytes: reading the same bytes again gives the same value.

   Sorted sets and maps compare as hash ones do, by what they hold, never by
   their comparator. So two sets whose elements differ give false, and never
   throw, whatever the types of the elements, whether either is sorted, in
   either order and at any depth.

   Only values compare so: a byte array in a query segment or a key, e.g.
   `{:file/hash <bytes>}`, still matches by identity. Use a string (hex,
   base64) for an id or a lookup value."
  {:examples {[1 1] true
              [(sorted-set 1 2 3) #{"a" "b" "c"}] false
              [#{"a" "b"} (sorted-set 1 2)] false
              [(sorted-set 1 2 3 4) #{1 2 3 4}] true
              [(sorted-set-by (constantly 0) 1) #{2}] false
              [{:a [(sorted-set 1 2)]} {:a [#{"a" "b"}]}] false
              [#{(sorted-set 1 2) :a :b :c :d} #{#{"a" "b"} :a :b :c :d}] false
              [[1 2] '(1 2)] true
              [#{} []] false
              [#{(byte-array [1 2])} #{(byte-array [1 2])}] true}}
  [a b]
  ;; not `=` first: with a sorted set in `a` or `b` it may throw, or answer
  ;; true for elements that differ
  (same-walk? a b))

;;-----------------------------------------------------------------------------
;; Digests
;;-----------------------------------------------------------------------------
(defn- canon-number
  [x]
  #?(:clj (cond (integer? x) (str x)
                (and (float? x)
                     (== x (Math/rint x))
                     (< (Math/abs (double x)) 9.0E15))
                  (str (long x))
                :else (str x))
     :cljs (if (and (js/Number.isInteger x) (< (js/Math.abs x) 9e15))
             (.toFixed x 0)
             (str x))))

(defn- bytes-hash
  "The length and two 32-bit hashes (FNV-1a, polynomial) of a byte array's
   bytes, unsigned: the same on CLJ and CLJS, in one pass, without a
   string of the bytes."
  [x]
  #?(:clj (let [^bytes a x
                n (alength a)]
            (loop [i 0
                   h1 2166136261
                   h2 0]
              (if (< i n)
                (let [b (bit-and (aget a i) 0xff)]
                  (recur (inc i)
                         (bit-and (unchecked-multiply (bit-xor h1 b) 16777619)
                                  0xffffffff)
                         (bit-and (unchecked-add (unchecked-multiply h2 31) b)
                                  0xffffffff)))
                (str n ":" h1 "-" h2))))
     :cljs (let [n (.-length x)]
             (loop [i 0
                    h1 2166136261
                    h2 0]
               (if (< i n)
                 (let [b (bit-and (aget x i) 0xff)]
                   (recur (inc i)
                          (unsigned-bit-shift-right (js/Math.imul (bit-xor h1 b)
                                                                  16777619)
                                                    0)
                          (unsigned-bit-shift-right (+ (js/Math.imul h2 31) b)
                                                    0)))
                 (str n ":" h1 "-" h2))))))

(defn- canon
  "A string for plain data that is the same on CLJ and CLJS, whatever the
   order of map and set entries."
  [x]
  (cond (nil? x) "n"
        (string? x) (str "s" (count x) ":" x)
        (keyword? x) (str "k" (subs (str x) 1))
        (symbol? x) (str "y" x)
        (boolean? x) (if x "T" "F")
        (number? x) (str "d" (canon-number x))
        (uuid? x) (str "u" x)
        (inst? x) (str "t" (inst-ms x))
        (tagged-literal? x) (str "#" (:tag x) " " (canon (:form x)))
        (map? x)
          (str "{"
               (apply str
                 (sort (map (fn [[k v]] (str (canon k) "=" (canon v) ",")) x)))
               "}")
        (set? x) (str "#{" (apply str (sort (map #(str (canon %) ",") x))) "}")
        (sequential? x) (str "[" (apply str (map #(str (canon %) ",") x)) "]")
        ;; by length and a hash of their bytes
        (byte-array? x) (str "b" (bytes-hash x))
        ;; by type and text, not pr-str, which may print an identity hash
        :else (str "?" #?(:clj (.getName (class x))
                          :cljs (pr-str (type x)))
                   ":" x)))

(defn- u32
  [x]
  #?(:clj (bit-and x 0xffffffff)
     :cljs (unsigned-bit-shift-right x 0)))

(defn- mul32
  [a b]
  #?(:clj (bit-and (unchecked-multiply (long a) (long b)) 0xffffffff)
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
