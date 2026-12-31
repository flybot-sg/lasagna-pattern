(ns sg.flybot.lasagna.remote.format
  "Wire formats: how a value becomes text or bytes and back. The pull API
   (`remote`) and sync (`remote.sync`) share them, and pick one per request
   or connection by content negotiation, Ring style: a format is named by
   its media type.

   | Format             | Media type                    | Encodes to | Platforms |
   |--------------------|-------------------------------|------------|-----------|
   | `transit-json`     | `application/transit+json`    | text       | CLJ, CLJS |
   | `edn`              | `application/edn`             | text       | CLJ, CLJS |
   | `transit-msgpack`  | `application/transit+msgpack` | bytes      | CLJ       |
   | `remote.format.cbor/cbor` | `application/cbor`     | bytes      | CLJ, CLJS |

   `formats` lists the default ones, transit+json first. Bytes are a
   `byte[]` on the JVM and a `Uint8Array` in JS.

   ## Types a format has no syntax for

   Give every format the same `:handlers`, keyed by tag, as for
   `sg.flybot.lasagna.sync.edn`:

   ```clojure
   {'time/instant {:type  java.time.Instant          ; a class, or a JS constructor
                   :write str                        ; value -> a form the format has
                   :read  #(java.time.Instant/parse %)}}
   ```

   A value of `:type` (exactly, not a subclass) travels as its tag and its
   `:write` form: in EDN, `#time/instant \"...\"`; in transit, a transit tag;
   in CBOR, a named tag. The other side reads it back with `:read`.

   With `:strict?` (the default), encoding a value that is neither handled
   nor plain data (nil, booleans, strings, characters, symbols, keywords,
   numbers, UUIDs, dates, collections, tagged literals) throws, so that it
   fails where it is sent. Without it, other values are left to the
   format, e.g. transit writes a record as a map. Decoding a tag with no
   handler always throws: what a peer sends is untrusted."
  (:refer-clojure :exclude [format])
  (:require [clojure.string :as str]
            [cognitect.transit :as transit]
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as reader])
            sg.flybot.lasagna.tagged)
  #?(:clj (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
                   [clojure.lang TaggedLiteral]
                   [com.cognitect.transit DefaultReadHandler])))

(defprotocol Format
  (id [f]
    "A keyword naming the format, e.g. `:transit-json`.")
  (media-type [f]
    "Its media type, e.g. `\"application/transit+json\"`.")
  (binary? [f]
    "Whether it encodes to bytes rather than text.")
  (encode [f v]
    "`v` as text, or bytes when `binary?`. Throws when `v` holds a value
     the format cannot write.")
  (decode [f data]
    "The value `data` (text, or bytes when `binary?`) holds. Throws when it
     holds none: what a peer sends is untrusted, and the caller refuses it."))

(defn token
  "The format's name in places a media type cannot go, e.g. a WebSocket
   subprotocol or a query parameter: its media subtype, `\"transit+json\"`."
  [f]
  (let [mt (media-type f)]
    (subs mt (inc (str/index-of mt "/")))))

(defn ^:no-doc tagged
  "`x` with every value that has a handler replaced by a tagged literal of
   its tag and `:write` form. With `strict?`, a value that is neither plain
   nor handled throws."
  [x handlers strict?]
  (if (and (empty? handlers) (not strict?))
    x
    (sg.flybot.lasagna.tagged/tagged
      x
      handlers
      (when strict?
        (fn [type-name]
          (throw (ex-info (str "No handler for " type-name)
                          {:type :no-handler :value-type type-name})))))))

(defn- reader-of
  "The `:read` fn of `tag` (a symbol), throwing for an unknown one."
  [handlers tag]
  (or (get-in handlers [tag :read])
      (throw (ex-info (str "No handler for tag " tag) {:type :no-handler :tag tag}))))

;;=============================================================================
;; Text and bytes
;;=============================================================================

(defn ^:no-doc utf8-bytes
  "`s` as UTF-8 bytes."
  [s]
  #?(:clj  (.getBytes ^String s "UTF-8")
     :cljs (.encode (js/TextEncoder.) s)))

(defn ^:no-doc utf8-string
  "UTF-8 `bs` as a string; malformed input is replaced, not refused."
  [bs]
  #?(:clj  (String. ^bytes bs "UTF-8")
     :cljs (.decode (js/TextDecoder.) bs)))

(defn ^:no-doc encode-bytes
  "`v` encoded with `f`, as bytes whatever the format."
  [f v]
  (let [data (encode f v)]
    (if (binary? f) data (utf8-bytes data))))

(defn ^:no-doc decode-bytes
  "The value bytes `bs` hold, encoded with `f`."
  [f bs]
  (decode f (if (binary? f) bs (utf8-string bs))))

;;=============================================================================
;; EDN
;;=============================================================================

(defn edn
  "EDN text. Options: `:handlers`, `:strict?` (default true)."
  ([] (edn {}))
  ([{:keys [handlers strict?] :or {strict? true}}]
   (let [readers (into {} (map (fn [[tag {r :read}]] [tag r])) handlers)
         default (fn [tag _] (reader-of {} tag))]
     (reify Format
       (id [_] :edn)
       (media-type [_] "application/edn")
       (binary? [_] false)
       (encode [_ v]
         (binding [*print-length* nil
                   *print-level*  nil
                   *print-meta*   false]
           (pr-str (tagged v handlers strict?))))
       (decode [_ text]
         #?(:clj  (edn/read-string {:readers readers :default default} text)
            :cljs (reader/read-string {:readers readers :default default} text)))))))

;;=============================================================================
;; Transit
;;=============================================================================

(def ^:private tagged-handler
  "Writes a tagged literal as a transit tag."
  (transit/write-handler (fn [t] (str (:tag t))) (fn [t] (:form t))))

(defn- transit-read-handlers [handlers]
  (into {"list" (transit/read-handler #(apply list %))}   ; a list, not a seq
        (map (fn [[tag {r :read}]] [(str tag) (transit/read-handler r)]))
        handlers))

#?(:cljs
   (defn- refuse-tagged-values!
     "Throws when `x` holds a value of a tag with no handler. transit-js
      calls its default handler only for scalar tags: a composite one (how a
      handled value is written) comes back as a tagged value."
     [x]
     (cond
       (transit/tagged-value? x) (reader-of {} (symbol (.-tag ^js x)))
       (map? x)                  (run! (fn [[k v]] (refuse-tagged-values! k) (refuse-tagged-values! v)) x)
       (coll? x)                 (run! refuse-tagged-values! x))))

#?(:cljs
   (defn- unknown-tag?
     "Whether transit+json `text` may hold a composite tag outside `known`,
      so that the decoded value needs `refuse-tagged-values!`. A tag is
      spelled out where it is first used (later ones refer back to it), so
      the text shows every tag, unless a `\\u` escape hides one."
     [known text]
     (or (str/includes? text "\\u")
         (boolean (some #(not (known (second %))) (re-seq #"\"~#([^\"]+)\"" text))))))

(defn- transit-format
  [kind type {:keys [handlers strict?] :or {strict? true}}]
  (let [rh      (transit-read-handlers handlers)
        default #?(:clj  (reify DefaultReadHandler
                           (fromRep [_ tag _] (reader-of {} (symbol tag))))
                   :cljs (fn [tag _] (reader-of {} (symbol tag))))
        binary  (= :msgpack type)]
    #?(:clj
       (let [wh (transit/write-handler-map {TaggedLiteral tagged-handler})
             rh (transit/read-handler-map rh)]
         (reify Format
           (id [_] kind)
           (media-type [_] (str "application/transit+" (name type)))
           (binary? [_] binary)
           (encode [_ v]
             (let [out (ByteArrayOutputStream.)]
               (transit/write (transit/writer out type {:handlers wh})
                              (tagged v handlers strict?))
               (if binary (.toByteArray out) (.toString out "UTF-8"))))
           (decode [_ data]
             (let [in (ByteArrayInputStream. (if binary ^bytes data (.getBytes ^String data "UTF-8")))]
               (transit/read (transit/reader in type {:handlers rh :default-handler default}))))))
       :cljs
       ;; a reader and a writer per message: transit-js clears its cache
       ;; only after a read or write that succeeds, so one that fails
       ;; would leave entries that the next message's references resolve to
       (let [wopts {:handlers {TaggedLiteral tagged-handler}}
             ropts {:handlers (assoc rh :default default)}   ; transit-cljs's place for it
             ;; transit-js's own composite tags, and ours
             known (into #{"'" "set" "list" "link" "cmap"} (map str) (keys handlers))]
         (reify Format
           (id [_] kind)
           (media-type [_] (str "application/transit+" (name type)))
           (binary? [_] binary)
           (encode [_ v] (transit/write (transit/writer type wopts) (tagged v handlers strict?)))
           (decode [_ data]
             (let [v (transit/read (transit/reader type ropts) data)]
               ;; a walk of the value only when its text calls for one
               (when (unknown-tag? known data) (refuse-tagged-values! v))
               v)))))))

(defn transit-json
  "Transit, JSON encoding: text. Options: `:handlers`, `:strict?` (default
   true)."
  ([] (transit-json {}))
  ([opts] (transit-format :transit-json :json opts)))

#?(:clj
   (defn transit-msgpack
     "Transit, MessagePack encoding: bytes; JVM only. Options: `:handlers`,
      `:strict?` (default true)."
     ([] (transit-msgpack {}))
     ([opts] (transit-format :transit-msgpack :msgpack opts))))

;;=============================================================================
;; Choosing one
;;=============================================================================

(defn formats
  "The default formats, preferred first: transit+json, EDN, and on the JVM
   transit+msgpack. Options, for each: `:handlers`, `:strict?`."
  ([] (formats {}))
  ([opts]
   (cond-> [(transit-json opts) (edn opts)]
     #?@(:clj [true (conj (transit-msgpack opts))]))))

(defn- media-range
  "`\"application/edn;q=0.5\"` as `[\"application/edn\" 0.5]`. The type is
   `\"\"`, which names no format, when `s` has none, e.g. `\";;\"`."
  {:examples {[";;"] ["" 1.0]}}
  [s]
  (let [[mt & params] (map str/trim (str/split s #";"))
        q (some (fn [p]
                  (when-let [[_ v] (re-matches #"(?i)q\s*=\s*([0-9.]+)" p)]
                    (parse-double v)))
                params)]
    ;; split drops trailing empty strings: of ";;" it leaves nothing
    [(str/lower-case (or mt "")) (or q 1.0)]))

(defn by-media-type
  "The format of `fs` named by `content-type`, a header value that may have
   parameters, e.g. `\"application/edn; charset=utf-8\"`; nil when none is."
  [fs content-type]
  (when content-type
    (let [[mt] (media-range content-type)]
      (some #(when (= mt (media-type %)) %) fs))))

(defn by-token
  "The format of `fs` whose `token` is `t`, or nil."
  [fs t]
  (some #(when (= t (token %)) %) fs))

(defn- matches? [range f]
  (let [mt (media-type f)]
    (or (= "*/*" range)
        (= range mt)
        (and (str/ends-with? range "/*")
             (str/starts-with? mt (subs range 0 (dec (count range))))))))

(defn negotiate
  "The format of `fs` an `Accept` header value asks for: the acceptable one
   with the highest q; between equals, the one the header names first,
   then the first of `fs`. The first of `fs` without a header; nil when the
   header accepts none of them."
  [fs accept]
  (if (str/blank? accept)
    (first fs)
    (let [ranges (->> (str/split accept #",")
                      (remove str/blank?)
                      (map-indexed (fn [i r] (conj (media-range r) i))))
          rank   (fn [f]
                   ;; the most specific range that matches decides
                   (when-let [[_ q pos] (->> ranges
                                             (filter #(matches? (first %) f))
                                             (sort-by #(count (first %)) >)
                                             first)]
                     (when (pos? q) [(- q) pos])))]
      (->> fs
           (keep-indexed (fn [i f] (when-let [r (rank f)] (conj r i f))))
           (sort-by #(subvec % 0 3))
           first
           peek))))
