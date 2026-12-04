(ns sg.flybot.pullable.remote.sync.chunk
  "How a message's text is cut into the frames a transport sends, and put
   back together on the other side.

   WebSocket servers limit the size of a text message (Jetty's default is
   64 KB), so `chunked` sends a long one in several frames. A transport
   with no such limit can use `whole`. Implement `Framing` for another
   scheme; both sides of a connection must use the same one."
  )

(def default-size
  "Characters per frame: at most 48 KB of UTF-8, under the 64 KB text
   message limit common in servers (e.g. Jetty's default)."
  16384)

(def default-max-size
  "Characters a reassembled message may have, 16M."
  16777216)

(defprotocol Framing
  (frames [f id text]
    "The frames that carry `text`. `id` names the message: two messages
     sent one after the other on a channel have different ids. A channel
     sends a message's frames in order, and those of one message at a
     time.")
  (reassemble [f state frame]
    "Feed one received frame. Returns `[state text]`: `text` is a whole
     message, or nil while one is incomplete. `state` starts nil, one per
     channel. A message over the size limit gives `[nil ::too-large]`; a
     frame that does not continue the message being reassembled,
     `[nil ::bad-chunk]`."))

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

(defn- whole-frame
  "A frame that is a message by itself."
  [frame max-size]
  (if (> (count frame) max-size) [nil ::too-large] [nil frame]))

(defn chunked
  "Frames of at most `:size` characters (default `default-size`): a text
   that fits goes as it is, a longer one as chunks
   `<mark><id>:<i>:<n>:<piece>`. A reassembled message may have
   `:max-size` characters (default `default-max-size`)."
  ([] (chunked {}))
  ([{:keys [size max-size] :or {size default-size max-size default-max-size}}]
   (reify Framing
     (frames [_ id text]
       (if (<= (count text) size)
         [text]
         (let [ps (pieces text size)
               n  (count ps)]
           (into [] (map-indexed (fn [i p] (str mark id ":" i ":" n ":" p))) ps))))
     (reassemble [_ state frame]
       (if-not (and (pos? (count frame)) (= mark (subs frame 0 1)))
         (whole-frame frame max-size)
         (let [[_ id i n piece] (re-find #"(?s)^.([^:]*):(\d+):(\d+):(.*)$" frame)
               i     (some-> i parse-long)
               n     (some-> n parse-long)
               state (if (= 0 i) {:id id :n n :parts [] :size 0} state)]
           (cond
             (not (and i n (pos? n) (= id (:id state)) (= n (:n state)) (= i (count (:parts state)))))
             [nil ::bad-chunk]

             (> (+ (:size state) (count piece)) max-size)
             [nil ::too-large]

             :else
             (let [state (-> state (update :parts conj piece) (update :size + (count piece)))]
               (if (= n (count (:parts state)))
                 [nil (apply str (:parts state))]
                 [state nil])))))))))

(defn whole
  "One frame per message, of at most `:max-size` characters (default
   `default-max-size`), for a transport with no frame size limit."
  ([] (whole {}))
  ([{:keys [max-size] :or {max-size default-max-size}}]
   (reify Framing
     (frames [_ _ text] [text])
     (reassemble [_ _ frame] (whole-frame frame max-size)))))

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

  ;; whole: one frame, whatever its size, up to the limit
  (frames (whole) 1 text) ;=> [text]
  (reassemble (whole) nil text) ;=> [nil text]
  (reassemble (whole {:max-size 3}) nil text) ;=> [nil ::too-large]
  )
