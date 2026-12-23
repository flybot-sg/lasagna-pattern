(ns sg.flybot.pullable.sync.store
  "`Store` implementations for a client's subscriptions.

   - `memory-store`        — an atom; lost on restart (CLJ and CLJS)
   - `file-store`          — one EDN file (CLJ)
   - `local-storage-store` — the browser's `localStorage` (CLJS)

   The file and `localStorage` stores write values as EDN, so they hold
   anything EDN can: keywords, symbols, maps with any keys, `#uuid` and
   `#inst`. For other types, e.g. `java.time` values, pass `:handlers` (see
   `sync.edn`): they are written as tagged elements. A regex inside a
   pattern is not EDN and cannot be stored."
  (:require
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.edn :as sync-edn]
   #?(:clj [clojure.java.io :as io])))

(defn- ok [cb v] (cb {:result v}))

(defn- failed [cb e]
  (cb {:error {:type :store :message (or (ex-message e) (str e))}}))

;;=============================================================================
;; Memory
;;=============================================================================

(defn memory-store
  "A `Store` in an atom. Callbacks are called synchronously."
  []
  (let [items (atom {})]
    (reify sync/Store
      (load-item [_ k cb] (ok cb (get @items k)))
      (save-item [_ k v cb] (swap! items assoc k v) (ok cb k))
      (remove-item [_ k cb] (swap! items dissoc k) (ok cb k))
      (item-keys [_ cb] (ok cb (set (keys @items)))))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.sync :as sync])
  (defn sync-call [f & args] (let [r (atom nil)] (apply f (concat args [#(reset! r %)])) @r))

  (def m (memory-store))
  (sync-call sync/save-item m :a {:x 1}) ;=> {:result :a}
  (sync-call sync/load-item m :a) ;=> {:result {:x 1}}
  (sync-call sync/item-keys m) ;=> {:result #{:a}}
  (sync-call sync/remove-item m :a) ;=> {:result :a}
  (sync-call sync/load-item m :a) ;=> {:result nil}
  )

;;=============================================================================
;; File (CLJ)
;;=============================================================================

#?(:clj
   (defn- move!
     "Move `from` over `to`, atomically when the file system can; throws on
      failure."
     [^java.io.File from ^java.io.File to]
     (let [opts (fn [& os] (into-array java.nio.file.CopyOption os))]
       (try
         (java.nio.file.Files/move (.toPath from) (.toPath to)
                                   (opts java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                         java.nio.file.StandardCopyOption/ATOMIC_MOVE))
         (catch java.nio.file.AtomicMoveNotSupportedException _
           (java.nio.file.Files/move (.toPath from) (.toPath to)
                                     (opts java.nio.file.StandardCopyOption/REPLACE_EXISTING)))))))

#?(:clj
   (defn file-store
     "A `Store` in one EDN file at `path`, read once and rewritten on every
      change: written to a temporary file, then moved over it (atomically
      where the file system allows), so a crash leaves the old file or the
      new one. Concurrent saves are serialised and the last state wins.
      Callbacks are called synchronously; a write the file system refuses
      (an `IOException`) gives `{:error {:type :store}}`. Options:
      `:handlers`."
     ([path]
      (file-store path {}))
     ([path opts]
     (let [file  (io/file path)
           items (atom (if (.exists file) (sync-edn/read (slurp file) opts) {}))
           ;; under the lock, so a later save never loses to an earlier
           ;; one; memory changes only once the file has
           update! (fn [f]
                     (locking items
                       (let [m (f @items)]
                         (when-let [dir (.getParentFile file)] (.mkdirs dir))
                         (let [tmp (io/file (str path ".tmp"))]
                           (spit tmp (sync-edn/write m opts))
                           (move! tmp file))
                         (reset! items m))))]
       (reify sync/Store
         (load-item [_ k cb] (ok cb (get @items k)))
         (save-item [_ k v cb]
           (try (update! #(assoc % k v)) (ok cb k)
                (catch java.io.IOException e (failed cb e))))
         (remove-item [_ k cb]
           (try (update! #(dissoc % k)) (ok cb k)
                (catch java.io.IOException e (failed cb e))))
         (item-keys [_ cb] (ok cb (set (keys @items)))))))))

^:rct/test
(comment
  ;; the file store survives a restart, with EDN values of any shape
  (def path (str (System/getProperty "java.io.tmpdir") "/lasagna-sync-store-test-" (random-uuid) ".edn"))
  (def value {:pattern '{:posts {{:post/id 1} ?p}} :state {:cells {[:a {:id 1}] 1}} :id (random-uuid)})
  (sync-call sync/save-item (file-store path) [:sub 1] value) ;=> {:result [:sub 1]}
  (= value (:result (sync-call sync/load-item (file-store path) [:sub 1]))) ;=> true
  (sync-call sync/item-keys (file-store path)) ;=> {:result #{[:sub 1]}}
  (sync-call sync/remove-item (file-store path) [:sub 1]) ;=> {:result [:sub 1]}
  (sync-call sync/item-keys (file-store path)) ;=> {:result #{}}

  ;; concurrent saves: every one of them is in the file afterwards
  (def fs (file-store path))
  (run! deref (doall (for [i (range 50)] (future (sync-call sync/save-item fs i i)))))
  (count (:result (sync-call sync/item-keys (file-store path)))) ;=> 50

  ;; a failed write is an error, not silence, and is not remembered either
  (def bad (file-store "/dev/null/x/store.edn"))
  (-> (sync-call sync/save-item bad :k 1) :error :type) ;=> :store
  (sync-call sync/load-item bad :k) ;=> {:result nil}
  (.delete (clojure.java.io/file path)) ;=> true
  )

;;=============================================================================
;; localStorage (CLJS)
;;=============================================================================

#?(:cljs
   (defn local-storage-store
     "A `Store` in the browser's `localStorage`, one entry per key under
      `prefix` (default \"lasagna-sync/\"). Callbacks are called
      synchronously; a write the browser refuses (a `DOMException`, e.g.
      over quota) gives `{:error {:type :store}}`. Options:
      `:handlers`."
     ([]
      (local-storage-store "lasagna-sync/"))
     ([prefix]
      (local-storage-store prefix {}))
     ([prefix opts]
      (let [ls     js/localStorage
            ->name #(str prefix (sync-edn/write % opts))]
        (reify sync/Store
          (load-item [_ k cb]
            (ok cb (some-> (.getItem ls (->name k)) (sync-edn/read opts))))
          (save-item [_ k v cb]
            (let [text (sync-edn/write v opts)]
              (try (.setItem ls (->name k) text) (ok cb k)
                   (catch js/DOMException e (failed cb e)))))
          (remove-item [_ k cb]
            (.removeItem ls (->name k))
            (ok cb k))
          (item-keys [_ cb]
            (ok cb (set (for [i (range (.-length ls))
                              :let [n (.key ls i)]
                              :when (.startsWith n prefix)]
                          (sync-edn/read (subs n (count prefix)) opts))))))))))
