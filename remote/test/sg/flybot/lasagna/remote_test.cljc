(ns sg.flybot.lasagna.remote-test
  (:require [clojure.test :as t]
            [sg.flybot.lasagna.remote :refer [encode make-handler wrap-api]]))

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

#?(:clj (t/deftest wrap-api-kept-1
          (t/is (= (:status ((make-handler (fn [_] {:data {}}) {:path "/v1"})
                              {:uri "/other" :request-method :get :headers {}}
                              identity
                              identity))
                   404))))

#?(:clj (t/deftest wrap-api-kept-2
          (t/is (= ((wrap-api (fn [_ _ raise] (raise (ex-info "down" {})))
                              (fn [_] {:data {}}))
                     {:uri "/other" :request-method :get}
                     identity
                     ex-message)
                   "down"))))

#?(:clj (t/deftest wrap-api-kept-3
          (t/is (= ((wrap-api (fn
                                ([_] {:status 200})
                                ([_ respond _] (respond {:status 200})))
                              (fn [_] {:data {}}))
                     {:uri "/other" :request-method :get}
                     identity
                     identity)
                   {:status 200}))))
