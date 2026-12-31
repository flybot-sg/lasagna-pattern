(ns sg.flybot.flybot-site.server.system.s3-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.s3 :as s3 :refer
             [make-upload-handler]]
            [sg.flybot.lasagna.testing :refer [like?]]))

(defn- image-file
  [head]
  (doto (java.io.File/createTempFile "test" ".js")
    .deleteOnExit
    (spit (str head "data") :encoding "ISO-8859-1")))

(deftest image-ext-test
  (is (= ["png" "jpg" "gif" "webp" nil nil]
         (map (comp #'s3/image-ext image-file)
           ["\u0089PNG\r\n\u001a\n" "\u00ff\u00d8\u00ff\u00e0" "GIF89a"
            "RIFF\n\n\n\nWEBP" "alert(1)//PNG" ""]))))

(deftest make-upload-handler-test
  ;; Local upload test
  (is (like? [#"/uploads/.*\.gif" nil]
             (let [handler (make-upload-handler {:type :local
                                                 :dir "/tmp/test-uploads"})]
               (map #(:url (handler (image-file %))) ["GIF89a" "alert(1)"])))))
