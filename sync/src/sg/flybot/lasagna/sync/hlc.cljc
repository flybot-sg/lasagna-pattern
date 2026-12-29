(ns sg.flybot.lasagna.sync.hlc
  "Hybrid logical clock (HLC): a timestamp that follows wall-clock time but
   still orders events when clocks are equal or skewed.

   A timestamp is `[wall-ms counter]`. Timestamps compare with `compare`.
   Functions take the current wall time `now` (ms) as an argument, so they
   stay pure; `now-ms` reads the system clock.")

(def zero
  "The earliest timestamp."
  [0 0])

(defn now-ms
  "Current wall-clock time in ms."
  []
  #?(:clj (System/currentTimeMillis)
     :cljs (.now js/Date)))

(def max-counter
  "The largest counter a clock counts up to: 2^53-1, the last integer that is
   exact in JavaScript. A clock that would count past it goes on to the next
   ms instead."
  9007199254740991)

(defn- advance
  "The next timestamp after `[t c]`: one more on the counter or, when that is
   used up, the start of the next ms. A wall time of 2^53-1 ms or more is not
   moved on, as it could overflow; there the counter keeps counting."
  [[t c]]
  ;; 2^53-1 is also the last wall time that is exact in JavaScript
  (if (and (>= c max-counter) (< t max-counter)) [(inc t) 0] [t (inc c)]))

(defn tick
  "Timestamp for a local event after `clock`, at wall time `now`.

   The counter never goes above `max-counter` while the wall time is below
   2^53-1 ms: where it would, the timestamp is the start of the next ms."
  [[t _ :as clock] now]
  (if (> now t) [now 0] (advance clock)))

(defn observe
  "Clock after receiving `remote` at wall time `now`: later than both the
   local clock and `remote`.

   The counter never goes above `max-counter` while the wall time is below
   2^53-1 ms: where it would, the clock is the start of the next ms."
  [[t c :as clock] [rt rc :as remote] now]
  (let [t' (max t rt now)]
    (cond (= t' t rt) (advance [t' (max c rc)])
          (= t' t) (advance clock)
          (= t' rt) (advance remote)
          :else [t' 0])))

(defn later
  "The later of two timestamps."
  [a b]
  (if (neg? (compare a b)) b a))

(defn too-far?
  "Is `ts` more than `max-drift` ms ahead of `now`? A server should refuse
   such timestamps so that a client with a fast clock cannot win every
   conflict."
  [[t _] now max-drift]
  (> t (+ now max-drift)))

^:rct/test
(comment
  (tick [100 0] 200) ;=> [200 0]
  (tick [100 3] 100) ;=> [100 4]
  ;; a clock behind wall time still moves forward
  (tick [300 0] 200) ;=> [300 1]

  (observe [100 0] [150 2] 120) ;=> [150 3]
  (observe [100 5] [100 2] 90)  ;=> [100 6]
  (observe [100 0] [90 0] 200)  ;=> [200 0]

  (neg? (compare [100 9] [101 0])) ;=> true
  (later [100 1] [100 2]) ;=> [100 2]

  (too-far? [10000 0] 1000 5000) ;=> true
  (too-far? [5000 0] 1000 5000) ;=> false
  )

(defn timestamp?
  "Is `x` a valid timestamp, `[wall-ms counter]`: both non-negative ints, the
   counter at most `max-counter`? A clock goes on to the next ms rather than
   past its largest counter (see `tick`), so a larger one is not valid,
   whatever the wall time: a clock could not count on from it. The wall time
   itself has no upper limit here; see `too-far?` for one relative to now."
  [x]
  (and (vector? x)
       (= 2 (count x))
       (every? #(and (int? %) (not (neg? %))) x)
       (<= (peek x) max-counter)))
