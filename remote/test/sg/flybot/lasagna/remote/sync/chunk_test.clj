(ns sg.flybot.lasagna.remote.sync.chunk-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.remote.sync.chunk :as chunk :refer
             [chunked frames reassemble whole]]
            [sg.flybot.lasagna.testing :refer [like?]]))

(def ^:private text (apply str (repeat 7 "é😀x")))

(deftest chunked-test
  (let [f (chunked {:size 5})]
    ;; short messages go as they are
    (is (= ["{:a}"] (frames f 7 "{:a}")))
    ;; long ones in chunks, never splitting the surrogate pair of an emoji
    ; 28 chars
    (let [fs (frames f 7 text)]
      (is (true? (every? #(.startsWith ^String % "\u001e7:") fs)))
      (is (nil? (some #(#'chunk/high-surrogate? (last %)) fs)))
      (let [feed (fn feed [f fs]
                   (reduce (fn [[st _] fr]
                             (let [[_ t :as r] (reassemble f st fr)]
                               (if (keyword? t) (reduced r) r)))
                     [nil nil]
                     fs))]
        (is (= [nil text] (feed f fs)))
        ;; incomplete, then complete
        (is (like? {:id "7" :n 7} (first (reassemble f nil (first fs)))))
        ;; out of order, or over the limit
        (is (= [nil ::chunk/bad-chunk] (reassemble f nil (second fs))))
        (is (= [nil ::chunk/too-large]
               (feed (chunked {:size 5 :max-size 10}) fs)))
        (is (= [nil ::chunk/too-large]
               (reassemble (chunked {:max-size 3}) nil "{:a 1}")))
        (is (= [nil ::chunk/bad-chunk] (reassemble f nil "\u001egarbage")))
        ;; bytes: binary frames with a header, chunks when long
        (let [bs (byte-array (range 100))
              bf (chunked {:byte-size 40 :max-size 1000})]
          (is (= [4] (map count (frames bf 9 (byte-array 3)))))
          (let [bfs (frames bf 9 bs)]
            (is (= [40 40 40 32] ; 27 bytes a chunk, and a 13-byte header
                   (map count bfs)))
            (is (true? (every? bytes? bfs)))
            (is (= (vec bs) (vec (second (feed bf bfs)))))
            (is (= [] (vec (second (feed bf (frames bf 1 (byte-array 0)))))))
            (is (like? {:id 9 :n 4} (first (reassemble bf nil (first bfs)))))
            (is (= [nil ::chunk/bad-chunk] (reassemble bf nil (second bfs))))
            (is (= [nil ::chunk/too-large]
                   (feed (chunked {:byte-size 40 :max-size 50}) bfs)))
            (is (= [nil ::chunk/bad-chunk]
                   (reassemble bf nil (byte-array [7 1 2]))))
            (is (= [nil ::chunk/bad-chunk]
                   (reassemble bf nil (byte-array [1 1 2]))))
            (is (= [nil ::chunk/bad-chunk]
                   (reassemble bf nil (byte-array 0))))))))))

(deftest whole-test
  ;; one frame, whatever its size, up to the limit
  (is (= [text] (frames (whole) 1 text)))
  (is (= [nil text] (reassemble (whole) nil text)))
  (is (= [nil ::chunk/too-large] (reassemble (whole {:max-size 3}) nil text))))
