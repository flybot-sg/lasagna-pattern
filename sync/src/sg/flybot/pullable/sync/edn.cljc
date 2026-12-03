(ns sg.flybot.pullable.sync.edn
  "EDN with handlers for the types it has no syntax for.

   EDN's extension point is the tagged element, `#tag form`: a writer puts
   a tag on a form made of EDN, and a reader maps each tag to a function
   that builds the value back. Handlers name both sides, keyed by tag:

   ```clojure
   (def handlers
     {'time/instant {:type  java.time.Instant          ; a class, or a JS constructor
                     :write str                        ; value -> EDN form
                     :read  #(java.time.Instant/parse %)}})  ; form -> value

   (write {:at (java.time.Instant/now)} {:handlers handlers})
   ;=> \"{:at #time/instant \\\"2026-12-03T12:00:00Z\\\"}\"
   ```

   A type matches its handler exactly, not through subclasses. Writing a
   value that is neither EDN nor handled throws, so it fails where it is
   sent rather than where it is read. Handlers go wherever sync data is
   written or read: `remote.sync`'s `start` and `connect`, the file and
   `localStorage` stores, and `sync/registry` and `sync/client`, whose
   resume digests compare values by their tagged form."
  (:refer-clojure :exclude [read])
  (:require
   [clojure.walk :as walk]
   #?(:clj [clojure.edn :as edn]
      :cljs [cljs.reader :as reader])))

(defn- by-type [handlers]
  (into {} (map (fn [[tag h]] [(:type h) (assoc h :tag tag)])) handlers))

(defn- edn-value?
  "Whether EDN can write `v` as it is (collections are checked element by
   element)."
  [v]
  (or (nil? v) (boolean? v) (string? v) (char? v) (symbol? v) (keyword? v)
      (number? v) (uuid? v) (tagged-literal? v)
      #?(:clj (instance? java.util.Date v) :cljs (instance? js/Date v))
      (and (coll? v) (not (record? v)))))

(defn- type-name [v]
  #?(:clj (.getName (class v)) :cljs (or (some-> v type .-name) (str (type v)))))

(defn tagged
  "`x` with every value that has a handler replaced by its tagged literal,
   which prints as `#tag form`. With `strict?`, a value that is neither EDN
   nor handled throws; otherwise it is left as it is."
  ([x handlers]
   (tagged x handlers true))
  ([x handlers strict?]
   (let [index (by-type handlers)]
     (walk/prewalk
      (fn [v]
        (if-let [{:keys [tag write]} (get index (type v))]
          (tagged-literal tag (write v))
          (if (or (not strict?) (edn-value? v))
            v
            (throw (ex-info (str "No EDN handler for " (type-name v))
                            {:type :no-edn-handler :value-type (type-name v)})))))
      x))))

(defn write
  "`x` as an EDN string. Options: `:handlers`."
  ([x]
   (write x {}))
  ([x {:keys [handlers]}]
   (binding [*print-length* nil
             *print-level*  nil
             *print-meta*   false]
     (pr-str (tagged x handlers)))))

(defn read
  "A value from an EDN string. Options: `:handlers`."
  ([s]
   (read s {}))
  ([s {:keys [handlers]}]
   (let [readers (into {} (map (fn [[tag {r :read}]] [tag r])) handlers)]
     #?(:clj  (edn/read-string {:readers readers} s)
        :cljs (reader/read-string {:readers readers} s)))))

^:rct/test
(comment
  (def handlers
    {'time/instant {:type  java.time.Instant
                    :write str
                    :read  #(java.time.Instant/parse %)}
     'time/date    {:type  java.time.LocalDate
                    :write str
                    :read  #(java.time.LocalDate/parse %)}})
  (def at (java.time.Instant/ofEpochMilli 0))
  (def msg {:at at :on {(java.time.LocalDate/of 2026 12 3) #{at}} :n 1 :p '(?x)})

  ;; written as tagged elements, map keys and set members included
  (write {:at at} {:handlers handlers}) ;=> "{:at #time/instant \"1970-01-01T00:00:00Z\"}"
  (= msg (read (write msg {:handlers handlers}) {:handlers handlers})) ;=> true

  ;; plain EDN needs no handlers
  (read (write {:a [1 "x" #{:k}] :u #uuid "00000000-0000-0000-0000-000000000001"}))
  ;=> {:a [1 "x" #{:k}] :u #uuid "00000000-0000-0000-0000-000000000001"}

  ;; a value without a handler fails when written, saying which type
  (try (write {:at at}) (catch Exception e (ex-message e)))
  ;=> "No EDN handler for java.time.Instant"
  (defrecord R [a])
  (try (write {:r (->R 1)}) (catch Exception e (:type (ex-data e))))
  ;=> :no-edn-handler

  ;; and a tag without a reader fails when read
  (try (read "#time/instant \"x\"") (catch Exception e (some? (ex-message e)))) ;=> true

  ;; not strict: unhandled values are left alone
  (= at (:at (tagged {:at at} {} false))) ;=> true
  )
