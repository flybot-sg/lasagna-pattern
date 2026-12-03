(ns sg.flybot.pullable.sync.hlc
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

(defn tick
  "Timestamp for a local event after `clock`, at wall time `now`."
  [[t c] now]
  (if (> now t)
    [now 0]
    [t (inc c)]))

(defn observe
  "Clock after receiving `remote` at wall time `now`: later than both the
   local clock and `remote`."
  [[t c :as _clock] [rt rc :as _remote] now]
  (let [t' (max t rt now)]
    (cond
      (= t' t rt) [t' (inc (max c rc))]
      (= t' t)    [t' (inc c)]
      (= t' rt)   [t' (inc rc)]
      :else       [t' 0])))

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
