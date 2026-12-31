(ns sg.flybot.flybot-site.ui.core.log-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core.log :as log :refer
             [levels set-level! set-prefix!]]))

(deftest levels-test
  ;; Test level ordering
  (is (true?
        (< (levels :debug) (levels :info) (levels :warn) (levels :error)))))

(deftest should-log?-test
  ;; Test should-log? respects level
  (is (= [false false true true]
         (do (set-level! :warn)
             [(#'log/should-log? :debug) (#'log/should-log? :info)
              (#'log/should-log? :warn) (#'log/should-log? :error)]))))

(deftest format-msg-test
  ;; Test format-msg
  (is (= "[test] [info] \"hello\" {:a 1}"
         (do (set-level! :debug)
             (set-prefix! "[test]")
             (#'log/format-msg :info ["hello" {:a 1}]))))
  ;; Reset for other tests
  (is (nil? (do (set-prefix! "[blog]") (set-level! :debug) nil))))
