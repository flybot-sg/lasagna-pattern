(ns sg.flybot.flybot-site.server.system.s3
  "S3 operations for image uploads.

   Uses cognitect aws-api for streaming uploads to S3.

   Configuration:
   - S3_UPLOADS_BUCKET: Target bucket name
   - S3_UPLOADS_REGION: AWS region (default: ap-southeast-1)

   The module falls back to local filesystem if S3 is not configured,
   enabling local development without AWS credentials."
  (:require
   [cognitect.aws.client.api :as aws]
   [com.brunobonacci.mulog :as mu]
   [clojure.java.io :as io])
  (:import [java.util UUID]))

(defonce ^:private s3-client (atom nil))

(defn- get-client
  "Get or create S3 client for the configured region."
  [region]
  (or @s3-client
      (reset! s3-client (aws/client {:api :s3 :region region}))))

(def ^:private content-types
  "The content type of each image that an upload may hold, by extension."
  {"png" "image/png" "jpg" "image/jpeg" "gif" "image/gif" "webp" "image/webp"})

(defn- image-ext
  "The extension, a key of `content-types`, that the first bytes of `file` tell,
   or nil."
  [file]
  (let [head (with-open [in (io/input-stream file)] (String. (.readNBytes in 12) "ISO-8859-1"))]
    (condp re-find head
      #"^\x89PNG\r\n\x1a\n"  "png"
      #"^\xff\xd8\xff"        "jpg"
      #"^GIF8[79]a"           "gif"
      #"(?s)^RIFF.{4}WEBP"    "webp"
      nil)))

^:rct/test
(comment
  (defn image-file [head]
    (doto (java.io.File/createTempFile "test" ".js")
      .deleteOnExit
      (spit (str head "data") :encoding "ISO-8859-1")))
  (map (comp image-ext image-file)
       ["\u0089PNG\r\n\u001a\n" "\u00ff\u00d8\u00ff\u00e0" "GIF89a" "RIFF\n\n\n\nWEBP" "alert(1)//PNG" ""])
  ;=> ["png" "jpg" "gif" "webp" nil nil]
  )

(defn upload-to-s3!
  "Upload image `file` to S3 bucket.

   Args:
   - bucket: S3 bucket name
   - region: AWS region
   - file: File to upload
   - ext: its extension, a key of `content-types`

   Returns: {:url \"https://bucket.s3.region.amazonaws.com/key\"}"
  [bucket region file ext]
  (let [key (str "uploads/" (UUID/randomUUID) "." ext)
        client (get-client region)
        body (io/input-stream file)]
    (mu/log ::s3-upload-start :bucket bucket :key key)
    (let [result (aws/invoke client {:op :PutObject
                                     :request {:Bucket bucket
                                               :Key key
                                               :Body body
                                               :ContentType (content-types ext)}})]
      (if (:cognitect.anomalies/category result)
        (do
          (mu/log ::s3-upload-error :error result)
          (throw (ex-info "S3 upload failed" {:error result})))
        (let [url (str "https://" bucket ".s3." region ".amazonaws.com/" key)]
          (mu/log ::s3-upload-success :url url)
          {:url url})))))

(defn upload-local!
  "Upload image `file` to local filesystem (fallback for dev).

   Args:
   - uploads-dir: Local directory path
   - file: File to copy
   - ext: its extension, a key of `content-types`

   Returns: {:url \"/uploads/filename\"}"
  [uploads-dir file ext]
  (let [dir (io/file uploads-dir)
        _ (when-not (.exists dir) (.mkdirs dir))
        new-filename (str (UUID/randomUUID) "." ext)
        dest-file (io/file uploads-dir new-filename)]
    (io/copy file dest-file)
    (mu/log ::local-upload-success :filename new-filename)
    {:url (str "/uploads/" new-filename)}))

(defn make-upload-handler
  "Create upload handler based on configuration.

   Config is typed with :type dispatch:
   - {:type :s3 :bucket \"...\" :region \"...\"}
   - {:type :local :dir \"...\"}

   Returns: (fn [tempfile]) -> {:url ...}, or nil when `tempfile` is no png,
   jpg, gif or webp image"
  [{:keys [type bucket region dir]}]
  (case type
    :s3
    (do
      (mu/log ::upload-handler-init :type :s3 :bucket bucket :region region)
      (fn [tempfile]
        (some->> (image-ext tempfile) (upload-to-s3! bucket region tempfile))))

    :local
    (do
      (mu/log ::upload-handler-init :type :local :dir dir)
      (fn [tempfile]
        (some->> (image-ext tempfile) (upload-local! dir tempfile))))))

^:rct/test
(comment
  ;; Local upload test
  (let [handler (make-upload-handler {:type :local :dir "/tmp/test-uploads"})]
    (map #(:url (handler (image-file %))) ["GIF89a" "alert(1)"]))
  ;=>> [#"/uploads/.*\.gif" nil]
  )
