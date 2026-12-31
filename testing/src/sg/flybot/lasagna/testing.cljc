(ns sg.flybot.lasagna.testing
  "What the tests of the components share: a match of a part of an answer or
   of an error, and the `:examples` of functions as a test. Only for tests,
   and not released.")

(defn like?
  "Whether `actual` is as `expected` says, which may say only a part of it:

   - a map: the values at its keys are so, others may be there; nil is so
     of a key that is not there
   - a sequence: as many items, each so
   - a function: it holds for `actual`
   - a regex: found in the string `actual`
   - anything else: equal"
  {:examples {[{:a 1} {:a 1 :b 2}] true
              [{:a {:b 1}} {:a {:b 2}}] false
              [{:a nil} {}] true
              [{:a nil} {:a 1}] false
              [{:a 1} nil] false
              [[{:a 1} odd?] [{:a 1 :b 2} 3]] true
              [[1] [1 2]] false
              [[] nil] false
              [#"^b" "abc"] false
              [#"b" "abc"] true
              [#"b" nil] false
              [#{1} #{1 2}] false
              [nil nil] true}}
  [expected actual]
  (cond (map? expected) (and (map? actual)
                             (every? (fn [[k v]] (like? v (get actual k)))
                                     expected))
        (sequential? expected) (and (sequential? actual)
                                    (= (count expected) (count actual))
                                    (every? true? (map like? expected actual)))
        (fn? expected) (boolean (expected actual))
        (instance? #?(:clj java.util.regex.Pattern
                      :cljs js/RegExp
                      :cljr System.Text.RegularExpressions.Regex)
                   expected)
          (and (string? actual) (some? (re-find expected actual)))
        :else (= expected actual)))

(defn thrown
  "What calling `f` throws, as a map to match with [[like?]]: `:error/message`,
   `:error/data` and `:error/class`; nil where it throws nothing."
  [f]
  (try (f)
       nil
       (catch #?(:clj Throwable
                 :cljs :default
                 :cljr Exception)
         e
         {:error/message (ex-message e)
          :error/data (ex-data e)
          :error/class (type e)})))

(defn failing
  "The examples that do not hold among those of the functions `vars`, as text.
   A function as the answer is asked of what the call gives or throws."
  [vars]
  (vec
    (for [v vars
          :let [examples (:examples (meta v))]
          :when (map? examples)
          [arguments answer] examples
          :let [came (try (apply @v arguments)
                          (catch #?(:clj Throwable
                                    :cljs :default
                                    :cljr Exception)
                            e
                            e))]
          :when (not (if (and (fn? answer) (not (fn? came)))
                       (try (answer came)
                            (catch #?(:clj Throwable
                                      :cljs :default
                                      :cljr Exception)
                              _
                              false))
                       (= answer came)))]
      (str v
           " of "
           (pr-str arguments)
           " is "
           (pr-str came)
           (when-not (fn? answer) (str ", not " (pr-str answer)))))))

(defn failing-in
  "The examples that do not hold, as text: in Clojure those in the files below
   the folder `dir`, whose namespaces are loaded; elsewhere those of ours that
   are loaded, which the other tests need."
  [dir]
  #?(:clj (vec
            (for [file (sort (file-seq (java.io.File. (str dir))))
                  :when (re-find #"\.cljc?$" (str file))
                  :let [text (slurp file)]
                  :when (re-find #":examples\s*\{" text)
                  :let [space (second (read-string {:read-cond :allow} text))]
                  it (do (require space) (failing (vals (ns-interns space))))]
              it))
     :cljr (failing (for [space (all-ns)
                          :when (re-find #"^sg\.flybot\." (str space))
                          v (vals (ns-interns space))]
                      v))
     :cljs (throw (ex-info "No namespaces to look in" {:dir dir}))))
