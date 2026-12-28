(ns syzygy.home
  "Files under the Syzygy home directory. Everything here is readable only by its owner."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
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

(defn ^File worktrees
  "Next to the home directory, whose content tools may not touch."
  []
  (io/file (str (root) "-worktrees")))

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

(defn delete-tree!
  "Delete a file or directory. Links are deleted, not followed."
  [^File file]
  (when-not (Files/isSymbolicLink (.toPath file)) (run! delete-tree! (.listFiles file)))
  (io/delete-file file true))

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
   ;; :ask, :read-only or :auto. See syzygy.policy. /mode changes it until the user leaves.
   :mode :ask
   :rules []
   ;; For each provider :model, :effort and :search-model, such as {"codex" {:effort "high"}}.
   ;; What is missing is left to the CLI. /model and /effort change the first two.
   :providers {}
   :mcp {}
   ;; :network is :none, :local or :all. :write adds directories. See syzygy.sandbox.
   :sandbox {:enabled true :network :none :write []}
   ;; Folders that hold skills and agents, in the project and in the user's home. See syzygy.discover.
   :discover [".agents"]
   ;; Sizes are limits in characters. :tidy lets a model merge memories every :tidy-days.
   :memory {:preference-chars 2000 :project-chars 3000 :tidy true :tidy-days 7}
   ;; Deletes what has not been used for :days. See syzygy.cleanup.
   :cleanup {:enabled true :days 30}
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

(defn- settings
  "A check for a map that has only these keys."
  [checks]
  (fn [value] (and (map? value) (every? (fn [[k v]] (some-> (checks k) (as-> check (check v)))) value))))

(defn cli-value?
  "True for nothing and for a name that can be passed to a CLI without being taken for an option."
  [value]
  (or (nil? value) (and (string? value) (some? (re-matches #"[A-Za-z0-9][\w.:/@\[\]-]*" value)))))

(def ^:private config-checks
  {:provider #(or (nil? %) (string? %))
   :mode #{:ask :read-only :auto}
   :rules (fn [rules]
            (and (sequential? rules)
                 (every? #(and (string? (:tool %))
                               (contains? #{:allow :ask :deny} (:action %))
                               (or (nil? (:match %)) (string? (:match %))))
                         rules)))
   :providers (let [check (settings {:model cli-value? :effort cli-value? :search-model cli-value?})]
                #(and (map? %) (every? (fn [[id chosen]] (and (contains? #{"claude" "codex" "copilot"} id) (check chosen))) %)))
   :mcp #(and (map? %) (every? (fn [[k v]] (and (string? k) (seq (:command v)))) %))
   :limits #(and (map? %) (every? nat-int? (vals %)))
   :sandbox (settings {:enabled boolean?
                       :network #(contains? #{:none :local :all} %)
                       :write #(and (sequential? %) (every? string? %))})
   :discover #(and (sequential? %) (every? (fn [folder] (and (string? folder) (re-matches #"\.[a-z][a-z-]*" folder))) %))
   :memory (settings {:preference-chars pos-int? :project-chars pos-int? :tidy boolean? :tidy-days pos-int?})
   :cleanup (settings {:enabled boolean? :days pos-int?})
   :daemon (settings {:autostart boolean? :port nat-int? :workers nat-int? :catch-up-ms nat-int?})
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

(defn- with-setting
  "Every way to put a setting into the text of config.edn. A place inside a comment is one of them."
  [text section k value]
  (let [section (pr-str section), k (pr-str k), entry (str k " " (pr-str value))
        places (fn [pattern] (let [m (re-matcher pattern text)] (loop [found []] (if (.find m) (recur (conj found (.end m))) found))))]
    (concat
     (for [start (places (re-pattern (str section "\\s*\\{")))
           :let [end (or (str/index-of text "}" start) (count text))
                 inside (subs text start end)
                 existing (re-pattern (str k "\\s+[^\\s,}]+"))]]
       (str (subs text 0 start)
            (cond (re-find existing inside) (str/replace-first inside existing (str/re-quote-replacement entry))
                  (str/blank? inside) entry
                  :else (str entry " " inside))
            (subs text end)))
     (for [start (places #"\{") :let [others (subs text start)]]
       (str (subs text 0 start) section " {" entry "}" (when-not (re-find #"^\s*\}" others) "\n ") others)))))

(defn- with-entry
  "The same for a setting that is not part of a section."
  [text k value]
  (let [entry (str k " " (pr-str value))
        existing (re-matcher (re-pattern (str k "\\s+(\"[^\"]*\"|[^\\s,}]+)")) text)
        replaced (loop [found []]
                   (if (.find existing) (recur (conj found (str (subs text 0 (.start existing)) entry (subs text (.end existing))))) found))]
    (concat replaced
            (for [start (keep-indexed #(when (= \{ %2) (inc %1)) text) :let [others (subs text start)]]
              (str (subs text 0 start) entry (when-not (re-find #"^\s*\}" others) "\n ") others)))))

(defn- edits
  "Every way to change the setting at the end of a path of keys."
  [text path value]
  (let [[section k] (take-last 2 path)]
    (cond (nil? (next path)) (with-entry text (first path) value)
          (= 2 (count path)) (with-setting text section k value)
          ;; Where the inner section is missing, it is added as a whole.
          :else (concat (with-setting text section k value) (edits text (butlast path) {k value})))))

(defn set-setting!
  "Change one setting in config.edn, at the top or in sections. The rest of the file, comments
  included, stays as it is."
  [& setting]
  (config)
  (let [keys (butlast setting), value (last setting)
        file (.getCanonicalFile (path "config.edn"))
        text (if (.isFile file) (slurp file) "")
        text (if (str/blank? text) "{}\n" text)
        wanted (assoc-in (or (edn/read-string text) {}) keys value)
        changed (first (filter #(= wanted (try (edn/read-string %) (catch Exception _ nil)))
                               (edits text keys value)))]
    (when-not changed
      (util/fail! (str "Could not edit " file ". Set " (str/replace (pr-str (assoc-in {} keys value)) #"^\{|\}$" "")
                       " there yourself.")))
    (dir)
    (write-private! file changed)
    (config)))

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

(defn ^File repository
  "The project root, or for a linked worktree the root of the repository it belongs to."
  [directory]
  (let [root (project-root directory), link (io/file root ".git")]
    (or (when (and (.isFile link) (< (.length link) 5000))
          (when-let [[_ target] (re-matches #"(?s)gitdir:\s*(.+?)\s*" (slurp link))]
            (let [target (io/file target)
                  admin (.getCanonicalFile (if (.isAbsolute target) target (io/file root (str target))))
                  git (some-> (.getParentFile admin) .getParentFile)
                  back (io/file admin "gitdir")]
              ;; Both sides have to agree. Otherwise a downloaded folder could claim any repository.
              (when (and git (= "worktrees" (.getName (.getParentFile admin))) (= ".git" (.getName git)) (.isFile back)
                         (= (.getCanonicalFile link) (.getCanonicalFile (io/file (str/trim (slurp back))))))
                (.getParentFile git)))))
        root)))
