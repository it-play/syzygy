(ns syzygy.home
  "Files under the Syzygy home directory. Everything here is readable only by its owner."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [syzygy.util :as util])
  (:import [java.io File]
           [java.nio.file CopyOption Files LinkOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn ^File root []
  (.getCanonicalFile
   (io/file (or (System/getProperty "syzygy.home")
                (System/getenv "SYZYGY_HOME")
                (io/file (System/getProperty "user.home") ".syzygy")))))

(defn- restrict! [^File file mode]
  (try
    (let [wanted (PosixFilePermissions/fromString mode)]
      (when-not (= wanted (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0)))
        (Files/setPosixFilePermissions (.toPath file) wanted)))
    (catch UnsupportedOperationException _)))

(defn ^File dir
  "Create a private directory under the home directory and return it."
  [& parts]
  (let [^File file (apply io/file (root) parts)]
    (.mkdirs file)
    ;; The directory may have been created earlier with wider permissions.
    (restrict! (root) "rwx------")
    file))

(defn ^File path [& parts] (apply io/file (root) parts))

(defn write-private!
  "Replace a file atomically. It is never readable by other users, even while being written."
  [^File file text]
  (let [temp (File/createTempFile "write" ".tmp" (.getParentFile file))]
    (restrict! temp "rw-------")
    (spit temp text)
    (Files/move (.toPath temp) (.toPath file)
                (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING
                                        StandardCopyOption/ATOMIC_MOVE]))))

(defn- delete-tree! [file]
  (run! #(io/delete-file % true) (reverse (file-seq file))))

(defn sweep-temp!
  "Delete temporary files that a killed process left behind."
  []
  (doseq [^File file (.listFiles (dir "tmp"))
          :when (< (.lastModified file) (- (util/now) 3600000))]
    (delete-tree! file)))

(defn with-temp-dir
  "Call f with a private temporary directory, then delete the directory."
  [f]
  (let [temp (.toFile (Files/createTempDirectory (.toPath (dir "tmp")) "call"
                                                 (make-array FileAttribute 0)))]
    (try
      (f temp)
      (finally (delete-tree! temp)))))

(def default-config
  {:provider nil
   ;; :ask, :read-only or :auto. See syzygy.policy.
   :mode :ask
   :rules []
   :providers {}
   :mcp {}
   ;; :network is :none, :local or :all. :write adds directories. See syzygy.sandbox.
   :sandbox {:enabled true :network :none :write []}
   :limits {:max-steps 30
            :turn-timeout-ms (* 30 60 1000)
            :model-timeout-ms (* 5 60 1000)
            :tool-timeout-ms (* 2 60 1000)
            :tool-output-chars 20000
            :context-tokens 150000
            :max-depth 1
            :max-children 3}
   :daemon {:autostart false :port 0 :workers 4 :catch-up-ms (* 24 60 60 1000)}
   :event-retention-days 30})

(def ^:private config-checks
  {:provider #(or (nil? %) (string? %))
   :mode #{:ask :read-only :auto}
   :rules (fn [rules]
            (and (sequential? rules)
                 (every? #(and (string? (:tool %))
                               (contains? #{:allow :ask :deny} (:action %))
                               (or (nil? (:match %)) (string? (:match %))))
                         rules)))
   :providers map?
   :mcp #(and (map? %) (every? (fn [[k v]] (and (string? k) (seq (:command v)))) %))
   :limits #(and (map? %) (every? nat-int? (vals %)))
   :sandbox (fn [sandbox]
              (and (map? sandbox)
                   (every? (fn [[k v]]
                             (case k
                               :enabled (boolean? v)
                               :network (contains? #{:none :local :all} v)
                               :write (and (sequential? v) (every? string? v))
                               false))
                           sandbox)))
   :daemon (fn [daemon]
             (and (map? daemon)
                  (every? (fn [[k v]]
                            (case k
                              :autostart (boolean? v)
                              (:port :workers :catch-up-ms) (nat-int? v)
                              false))
                          daemon)))
   :event-retention-days pos-int?})

(defn config
  "Read config.edn. An unreadable or unknown setting is an error, so a mistyped rule is never
  silently ignored."
  []
  (let [file (path "config.edn")
        user (when (.exists file)
               (try (edn/read-string (slurp file))
                    (catch Exception e
                      (util/fail! (str "Cannot read " file ": " (ex-message e))))))]
    (when-not (or (nil? user) (map? user))
      (util/fail! (str file " must contain a map")))
    (doseq [[k v] user]
      (when-not (some-> (config-checks k) (as-> check (check v)))
        (util/fail! (str "Invalid setting " k " in " file))))
    (merge-with #(if (and (map? %1) (map? %2)) (merge %1 %2) %2) default-config user)))

(defn ^File workspace
  "The directory the user started from. bin/syzygy changes directory, so it passes the original."
  []
  (.getCanonicalFile (io/file (or (System/getenv "SYZYGY_CWD") (System/getProperty "user.dir")))))

(defn ^File project-root
  "The nearest parent that holds a Git repository, or the directory itself."
  [directory]
  (let [start (.getCanonicalFile (io/file directory))]
    (or (->> (iterate #(.getParentFile ^File %) start)
             (take-while some?)
             (filter #(Files/exists (.toPath (io/file % ".git")) (make-array LinkOption 0)))
             first)
        start)))
