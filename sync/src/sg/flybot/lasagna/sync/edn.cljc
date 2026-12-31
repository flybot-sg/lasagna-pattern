(ns sg.flybot.lasagna.sync.edn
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
   written or read: `remote.sync`'s `start` and `connect` (for their
   default formats; see `remote.format`), the file and `localStorage` stores, and `sync/registry`
   and `sync/client`, whose resume digests compare values by their tagged
   form."
  (:refer-clojure :exclude [read])
  (:require #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as reader])
            sg.flybot.lasagna.tagged))

(defn tagged
  "`x` with every value that has a handler replaced by its tagged literal,
   which prints as `#tag form`. With `strict?`, a value that is neither EDN
   nor handled throws; otherwise it is left as it is."
  ([x handlers] (tagged x handlers true))
  ([x handlers strict?]
   (sg.flybot.lasagna.tagged/tagged
     x
     handlers
     (when strict?
       (fn [type-name]
         (throw (ex-info (str "No EDN handler for " type-name)
                         {:type :no-edn-handler :value-type type-name})))))))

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
