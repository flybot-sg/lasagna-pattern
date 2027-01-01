(ns sg.flybot.lasagna.remote-test
  (:require [clojure.test :as t]
            [sg.flybot.lasagna.remote :refer [encode]]))

#?(:clj (t/deftest encode-kept-1
          (t/is (= (try (String. ^bytes
                                 (encode {:a (tagged-literal 'foo/bar 1)} :edn)
                                 "UTF-8")
                        (catch Exception _ :encode-throws))
                   "{:a #foo/bar 1}"))))

#?(:clj (t/deftest encode-kept-2
          (t/is (= (try (String. ^bytes
                                 (encode {:tags [(keyword "first name")]} :edn)
                                 "UTF-8")
                        (catch Exception _ :encode-throws))
                   :encode-throws))))

#?(:clj (t/deftest encode-kept-3
          (t/is (= (mapv (fn [v]
                           (try (encode v :edn)
                                :written
                                (catch Exception _ :encode-throws)))
                     [#"a+" #"" [#"a+"] {:a {:b [#"a+"]}}])
                   [:encode-throws :encode-throws :encode-throws
                    :encode-throws]))))
