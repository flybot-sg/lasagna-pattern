(ns sg.flybot.pullable.remote.sync.chunk
  "How a message, text or bytes (see `remote.format`), is cut into the
   frames a transport sends, and put back together on the other side.

   WebSocket servers limit the size of a message (Jetty's default is 64 KB),
   so `chunked` sends a long one in several frames. A transport with no
   such limit can use `whole`. Implement `Framing` for another scheme; both
   sides of a connection must use the same one.

   Bytes are a `byte[]` on the JVM and a `Uint8Array` in JS."
  #?(:clj (:import [java.nio ByteBuffer]
                   [java.util Arrays])))

(def ^:private default-size
  "Characters per text frame: at most 48 KB of UTF-8, under the 64 KB
   message limit common in servers (e.g. Jetty's default)."
  16384)

(def ^:private default-byte-size
  "Bytes per binary frame, with the frame's header: 48 KB."
  49152)

(def default-max-size
  "Characters, or bytes, a reassembled message may have: 16M."
  16777216)

(defprotocol Framing
  (frames [f id data]
    "The frames that carry `data`, text or bytes; a binary message gives
     binary frames. `id` names the message: two messages sent one after the
     other on a channel have different ids. A channel sends a message's
     frames in order, and those of one message at a time.")
  (reassemble [f state frame]
    "Feed one received frame, text or bytes. Returns `[state data]`: `data`
     is a whole message, or nil while one is incomplete. `state` starts
     nil, one per channel. A message over the size limit gives
     `[nil ::too-large]`; a frame that does not continue the message being
     reassembled, `[nil ::bad-chunk]`."))

(def ^:private mark
  "Starts a chunk frame; never the first character of EDN or JSON."
  "\u001e")

(defn- high-surrogate? [c]
  (let [n #?(:clj (int c) :cljs (.charCodeAt c 0))]
    (<= 0xD800 n 0xDBFF)))

(defn- pieces
  "`text` in pieces of at most `size` characters, never splitting a
   surrogate pair (half of one cannot be sent as text)."
  [text size]
  (loop [start 0 acc []]
    (if (>= start (count text))
      acc
      (let [end (min (count text) (+ start (max 2 size)))
            end (if (and (< end (count text)) (high-surrogate? (nth text (dec end))))
                  (dec end)
                  end)]
        (recur end (conj acc (subs text start end)))))))

(defn ^:no-doc bytes?*
  "Whether `x` is bytes: a `byte[]`, or a `Uint8Array`."
  [x]
  #?(:clj (bytes? x) :cljs (instance? js/Uint8Array x)))

(defn- size-of [data]
  (if (bytes?* data)
    #?(:clj (alength ^bytes data) :cljs (.-length data))
    (count data)))

(defn- whole-frame
  "A frame that is a message by itself."
  [frame max-size]
  (if (> (size-of frame) max-size) [nil ::too-large] [nil frame]))

;; Binary frames start with a byte saying what they are: `0`, a whole
;; message follows; `1`, a chunk: its message id, index and count as 32-bit
;; integers, then the piece.

(def ^:private header-size 13)

(defn- binary-frame
  "Bytes: `kind`, then the ints `[id i n]` when given, then `data` from
   `from` to `to`."
  [kind ints data from to]
  (let [hl (if ints header-size 1)]
    #?(:clj
       (let [bb (ByteBuffer/allocate (+ hl (- to from)))]
         (.put bb (byte kind))
         (doseq [x ints] (.putInt bb (unchecked-int x)))
         (.put bb ^bytes data (int from) (int (- to from)))
         (.array bb))
       :cljs
       (let [out (js/Uint8Array. (+ hl (- to from)))
             dv  (js/DataView. (.-buffer out))]
         (aset out 0 kind)
         (doseq [[k x] (map-indexed vector ints)] (.setInt32 dv (inc (* 4 k)) (bit-or x 0)))
         (.set out (.subarray data from to) hl)
         out))))

(defn- frame-kind [frame]
  #?(:clj (aget ^bytes frame 0) :cljs (aget frame 0)))

(defn- frame-ints
  "The `[id i n]` of a chunk frame."
  [frame]
  #?(:clj  (let [bb (ByteBuffer/wrap ^bytes frame)]
             (.get bb)
             [(.getInt bb) (.getInt bb) (.getInt bb)])
     :cljs (let [dv (js/DataView. (.-buffer frame) (.-byteOffset frame) (.-length frame))]
             [(.getInt32 dv 1) (.getInt32 dv 5) (.getInt32 dv 9)])))

(defn- tail [frame from]
  #?(:clj (Arrays/copyOfRange ^bytes frame (int from) (alength ^bytes frame))
     :cljs (.slice frame from)))

(defn- concat-bytes [parts size]
  #?(:clj  (let [out (byte-array size)]
             (reduce (fn [at ^bytes p] (System/arraycopy p 0 out at (alength p)) (+ at (alength p))) 0 parts)
             out)
     :cljs (let [out (js/Uint8Array. size)]
             (reduce (fn [at p] (.set out p at) (+ at (.-length p))) 0 parts)
             out)))

(defn- binary-frames [id data byte-size]
  (let [len (size-of data)]
    (if (<= (inc len) byte-size)
      [(binary-frame 0 nil data 0 len)]
      (let [step (- byte-size header-size)
            n    (quot (+ len step -1) step)]
        (mapv (fn [i]
                (binary-frame 1 [id i n] data (* i step) (min len (* (inc i) step))))
              (range n))))))

(defn- add-part
  "Add `piece` (of chunk `i` of `n`, message `id`) to `state`."
  [state id i n piece max-size join]
  (let [state (if (= 0 i) {:id id :n n :parts [] :size 0} state)]
    (cond
      (not (and i n (pos? n) (= id (:id state)) (= n (:n state)) (= i (count (:parts state)))))
      [nil ::bad-chunk]

      (> (+ (:size state) (size-of piece)) max-size)
      [nil ::too-large]

      :else
      (let [state (-> state (update :parts conj piece) (update :size + (size-of piece)))]
        (if (= n (count (:parts state)))
          [nil (join (:parts state) (:size state))]
          [state nil])))))

(defn chunked
  "Frames of at most `:size` characters (default 16384) for text:
   a text that fits goes as it is, a longer one as chunks
   `<mark><id>:<i>:<n>:<piece>`. For bytes, frames of at most `:byte-size`
   bytes (default 49152), each starting with a header. A
   reassembled message may have `:max-size` characters or bytes (default
   `default-max-size`)."
  ([] (chunked {}))
  ([{:keys [size byte-size max-size]
     :or   {size default-size byte-size default-byte-size max-size default-max-size}}]
   (reify Framing
     (frames [_ id data]
       (cond
         (bytes?* data)        (binary-frames id data byte-size)
         (<= (count data) size) [data]
         :else
         (let [ps (pieces data size)
               n  (count ps)]
           (into [] (map-indexed (fn [i p] (str mark id ":" i ":" n ":" p))) ps))))
     (reassemble [_ state frame]
       (cond
         (bytes?* frame)
         (case (when (pos? (size-of frame)) (frame-kind frame))
           0 (whole-frame (tail frame 1) max-size)
           1 (if (< (size-of frame) header-size)
               [nil ::bad-chunk]
               (let [[id i n] (frame-ints frame)]
                 (add-part state id i n (tail frame header-size) max-size concat-bytes)))
           [nil ::bad-chunk])

         (not (and (pos? (count frame)) (= mark (subs frame 0 1))))
         (whole-frame frame max-size)

         :else
         (let [[_ id i n piece] (re-find #"(?s)^.([^:]*):(\d+):(\d+):(.*)$" frame)]
           (add-part state id (some-> i parse-long) (some-> n parse-long) piece max-size
                     (fn [parts _] (apply str parts)))))))))

^:rct/test
(comment
  (def f (chunked {:size 5}))

  ;; short messages go as they are
  (frames f 7 "{:a}") ;=> ["{:a}"]

  ;; long ones in chunks, never splitting the surrogate pair of an emoji
  (def text (apply str (repeat 7 "é😀x")))   ; 28 chars
  (def fs (frames f 7 text))
  (every? #(.startsWith ^String % "\u001e7:") fs) ;=> true
  (some #(high-surrogate? (last %)) fs) ;=> nil
  (defn feed [f fs]
    (reduce (fn [[st _] fr]
              (let [[_ t :as r] (reassemble f st fr)]
                (if (keyword? t) (reduced r) r)))
            [nil nil] fs))
  (feed f fs) ;=> [nil text]

  ;; incomplete, then complete
  (first (reassemble f nil (first fs))) ;=>> {:id "7" :n 7}

  ;; out of order, or over the limit
  (reassemble f nil (second fs)) ;=> [nil ::bad-chunk]
  (feed (chunked {:size 5 :max-size 10}) fs) ;=> [nil ::too-large]
  (reassemble (chunked {:max-size 3}) nil "{:a 1}") ;=> [nil ::too-large]
  (reassemble f nil "\u001egarbage") ;=> [nil ::bad-chunk]

  ;; bytes: binary frames with a header, chunks when long
  (def bs (byte-array (range 100)))
  (def bf (chunked {:byte-size 40 :max-size 1000}))
  (map count (frames bf 9 (byte-array 3))) ;=> [4]
  (def bfs (frames bf 9 bs))
  (map count bfs) ;=> [40 40 40 32]   ; 27 bytes a chunk, and a 13-byte header
  (every? bytes? bfs) ;=> true
  (vec (second (feed bf bfs))) ;=> (vec bs)
  (vec (second (feed bf (frames bf 1 (byte-array 0))))) ;=> []
  (first (reassemble bf nil (first bfs))) ;=>> {:id 9 :n 4}
  (reassemble bf nil (second bfs)) ;=> [nil ::bad-chunk]
  (feed (chunked {:byte-size 40 :max-size 50}) bfs) ;=> [nil ::too-large]
  (reassemble bf nil (byte-array [7 1 2])) ;=> [nil ::bad-chunk]
  (reassemble bf nil (byte-array [1 1 2])) ;=> [nil ::bad-chunk]
  (reassemble bf nil (byte-array 0)) ;=> [nil ::bad-chunk]
  )

(defn whole
  "One frame per message, text or bytes, of at most `:max-size` characters
   or bytes (default `default-max-size`), for a transport with no frame
   size limit."
  ([] (whole {}))
  ([{:keys [max-size] :or {max-size default-max-size}}]
   (reify Framing
     (frames [_ _ data] [data])
     (reassemble [_ _ frame] (whole-frame frame max-size)))))

^:rct/test
(comment
  ;; one frame, whatever its size, up to the limit
  (frames (whole) 1 text) ;=> [text]
  (reassemble (whole) nil text) ;=> [nil text]
  (reassemble (whole {:max-size 3}) nil text) ;=> [nil ::too-large]
  )
