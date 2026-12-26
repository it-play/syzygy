(ns syzygy.tools
  "Built-in tools for time, files, commands, memory and earlier conversations."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home]
            [syzygy.memory :as memory]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.sandbox :as sandbox]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util])
  (:import [java.io File]
           [java.nio.file Files]
           [java.time ZoneId ZonedDateTime]
           [java.time.format DateTimeFormatter]))

(def ^:private current-time
  {:name "current_time" :risk :read :parallel? true
   :description "Return the current date and time."
   :schema (tool/object "zone?" (tool/string "IANA time zone such as Asia/Seoul; defaults to the local zone"))
   :run (fn [_ {:strs [zone]}]
          (let [^ZoneId zone (try (if zone (ZoneId/of zone) (ZoneId/systemDefault))
                                  (catch Exception _ (util/fail! (str "Unknown time zone: " zone))))]
            (.format (ZonedDateTime/now zone) DateTimeFormatter/ISO_ZONED_DATE_TIME)))})

;; Files

(defn- ^File resolve-file
  "The canonical file for a path, so that links cannot lead out of the workspace unnoticed."
  [{:keys [session]} path]
  (let [path (str/replace-first (or path ".") #"^~(?=/|$)"
                                (str/re-quote-replacement (System/getProperty "user.home")))
        file (io/file path)
        file (.getCanonicalFile (if (.isAbsolute file) file (io/file (:workspace session) path)))]
    ;; Java leaves a link in place when its target does not exist. Writing to it would create the target.
    (when (some #(Files/isSymbolicLink (.toPath ^File %))
                (take-while some? (iterate #(.getParentFile ^File %) file)))
      (util/fail! (str path " goes through a broken link")))
    file))

(defn- inside? [^File dir ^File file] (.startsWith (.toPath file) (.toPath (.getCanonicalFile dir))))

(def ^:private secret-file
  #"(?i)(^|/)(\.env(\..+)?|\.netrc|\.npmrc|\.pypirc|\.pgpass|id_[a-z0-9]+|.*\.(pem|key|p12|keystore)|credentials(\..+)?)$|/\.(ssh|gnupg|aws|kube)/")

(defn- assess-read [{:keys [session] :as ctx} {:strs [path]}]
  (let [file (resolve-file ctx path)]
    (cond
      (inside? (home/root) file) {:deny "Syzygy's own files are off limits"}
      (and (re-find secret-file (str file)) (not (str/ends-with? (str file) ".example")))
      {:ask "the file may contain secrets"}
      (not (inside? (io/file (:workspace session)) file)) {:ask "outside the workspace"})))

(def ^:private steering-file
  #"(^|/)(\.git/.*|\.syzygy\.md|AGENTS\.md|CLAUDE\.md|\.(zsh|bash)(rc|env|_profile)|\.z?profile|Library/LaunchAgents/.*)$")

(defn- assess-write [ctx {:strs [path] :as args}]
  (or (assess-read ctx args)
      (when (re-find steering-file (str (resolve-file ctx path)))
        {:ask "the file steers later commands or agents"})))

(defn- readable! [^File file]
  (cond
    (not (.exists file)) (util/fail! (str "No such file: " file))
    (.isDirectory file) (util/fail! (str file " is a directory. Use list_files."))
    (> (.length file) 10000000) (util/fail! (str file " is larger than 10 MB"))
    :else file))

(defn- read-text [^File file]
  (let [bytes (Files/readAllBytes (.toPath ^File (readable! file)))]
    (when (some zero? (take 8000 bytes)) (util/fail! (str file " is not a text file")))
    (String. bytes "UTF-8")))

(def ^:private path-subject #(get % "path" "."))

(def ^:private read-file
  {:name "read_file" :risk :read :parallel? true :untrusted? true
   :description "Read a text file. Returns numbered lines."
   :schema (tool/object "path" (tool/string "File path")
                        "offset?" (tool/integer "First line, from 1" 1 10000000)
                        "limit?" (tool/integer "Number of lines, 500 by default" 1 5000))
   :subject path-subject :assess assess-read
   :run (fn [ctx {:strs [path offset limit] :or {offset 1 limit 500}}]
          (let [lines (str/split (read-text (resolve-file ctx path)) #"\n" -1)
                shown (->> lines (drop (dec offset)) (take limit))
                left (- (count lines) (dec offset) (count shown))]
            (str (str/join "\n" (map-indexed #(str (+ offset %1) "\t" %2) shown))
                 (when (pos? left) (str "\n(" left " more lines; continue with offset " (+ offset (count shown)) ")")))))})

(def ^:private skipped-dirs #{".git" "node_modules" "target" ".cpcache" ".idea" ".venv" "dist" "build" "__pycache__"})

(defn- walk
  "Files below dir without build output, links or Syzygy's own files."
  [^File dir]
  (let [home (home/root)]
    (tree-seq #(.isDirectory ^File %)
              (fn [^File d]
                (->> (sort (.listFiles d))
                     (remove #(or (contains? skipped-dirs (.getName ^File %))
                                  (Files/isSymbolicLink (.toPath ^File %))
                                  (= home %)))))
              dir)))

(defn- relative [^File base ^File file] (str (.relativize (.toPath base) (.toPath file))))

(def ^:private list-files
  {:name "list_files" :risk :read :parallel? true :untrusted? true
   :description "List files below a directory. Skips build output and .git."
   :schema (tool/object "path?" (tool/string "Directory; defaults to the workspace")
                        "pattern?" (tool/string "Only paths that match, for example *.clj"))
   :subject path-subject :assess assess-read
   :run (fn [ctx {:strs [path pattern]}]
          (let [dir (resolve-file ctx path)
                _ (when-not (.isDirectory dir) (util/fail! (str "No such directory: " dir)))
                found (->> (walk dir)
                           (filter #(.isFile ^File %))
                           (map #(relative dir %))
                           (filter #(or (nil? pattern) (util/glob-match? pattern %)))
                           (take 501))]
            (str (str/join "\n" (take 500 found))
                 (when (> (count found) 500) "\n(more than 500 files; narrow the pattern)"))))})

(def ^:private search-files
  {:name "search_files" :risk :read :parallel? true :untrusted? true
   :description "Search file contents with a regular expression. Returns path:line: text."
   :schema (tool/object "pattern" (tool/string "Java regular expression")
                        "path?" (tool/string "Directory or file; defaults to the workspace")
                        "files?" (tool/string "Only paths that match, for example *.md"))
   :subject path-subject :assess assess-read
   :run (fn [ctx {:strs [pattern path files]}]
          (let [regex (try (re-pattern pattern)
                           (catch Exception e (util/fail! (str "Invalid pattern: " (ex-message e)))))
                base (resolve-file ctx path)
                found (for [^File file (walk base)
                            :when (and (.isFile file) (< (.length file) 1000000)
                                       ;; Reading these needs approval, which a search does not ask for.
                                       (or (= file base) (not (re-find secret-file (str file))))
                                       (or (nil? files) (util/glob-match? files (relative base file))))
                            :let [text (try (read-text file) (catch Exception _ nil))]
                            :when text
                            [n line] (map-indexed vector (str/split-lines text))
                            :when (re-find regex line)]
                        (str (if (= file base) (.getName file) (relative base file)) ":" (inc n) ": "
                             (util/one-line line 300)))
                found (doall (take 201 found))]
            (if (empty? found)
              "No matches"
              (str (str/join "\n" (take 200 found))
                   (when (> (count found) 200) "\n(more than 200 matches; narrow the search)")))))})

(def ^:private write-file
  {:name "write_file" :risk :write
   :description "Create a file or replace its whole content. Use edit_file for a small change."
   :schema (tool/object "path" (tool/string "File path") "content" (tool/string "Complete new content"))
   :subject path-subject :assess assess-write
   :run (fn [ctx {:strs [path content]}]
          (let [file (resolve-file ctx path)]
            (io/make-parents file)
            (spit file content)
            (str "Wrote " (count content) " characters to " file)))})

(def ^:private edit-file
  {:name "edit_file" :risk :write
   :description "Replace one passage in a text file. old_text must occur exactly once."
   :schema (tool/object "path" (tool/string "File path")
                        "old_text" (tool/string "Text to replace, without line numbers" :minLength 1)
                        "new_text" (tool/string "Replacement"))
   :subject path-subject :assess assess-write
   :run (fn [ctx {:strs [path old_text new_text]}]
          (let [file (resolve-file ctx path)
                text (read-text file)
                at (.indexOf ^String text ^String old_text)]
            (cond
              (neg? at) (util/fail! "old_text does not occur in the file. Read it again.")
              (not= at (.lastIndexOf ^String text ^String old_text))
              (util/fail! "old_text occurs more than once. Include more of the surrounding text.")
              :else (do (spit file (str (subs text 0 at) new_text (subs text (+ at (count old_text)))))
                        (str "Edited " file)))))})

;; Commands

(def ^:private forbidden
  "Commands that are refused whatever the configuration says. This catches accidents, also outside
  the sandbox."
  {"deletes the root or home directory"
   #"\brm\s+(?:-\S+\s+)*(?:--no-preserve-root\s+)?[\"']?(?:/|/\*|~/?|~/\*|\$HOME/?|\$\{HOME\}/?)[\"']?(?:\s|;|&|\||$)"
   "formats or overwrites a disk" #"\bmkfs\b|\bdiskutil\s+(?:erase|partition)|\bdd\b[^\n]*\bof=/dev/|>\s*/dev/(?:r?disk|sd|nvme)"
   "is a fork bomb" #":\s*\(\s*\)\s*\{[^}]*:\s*\|\s*:"
   "shuts down the computer" #"(?:^|[;&|]\s*)(?:sudo\s+)?(?:shutdown|reboot|halt|poweroff)\b"})

(defn- outside-sandbox
  "Why a command would run without the sandbox although the user wants one, or nil."
  [config requested?]
  (case (sandbox/state config)
    :on (when requested? "runs outside the sandbox, with full access to your files and the network")
    :missing "runs without a sandbox, because this system has none"
    :off nil))

(defn- sandbox-note
  "Say when the sandbox may explain a result. A network failure can go unnoticed in a pipeline."
  [config command exit output]
  (cond
    (and (= :none (get-in config [:sandbox :network]))
         (re-find #"https?://|\b(?:curl|wget|ssh|scp|rsync)\b|\bgit\s+(?:push|pull|fetch|clone|ls-remote)\b" command))
    "\n(The sandbox has no network access, so this command could not connect.)"
    (and (not= exit 0) (re-find #"(?i)operation not permitted|permission denied|could not resolve host|EPERM|ENOTFOUND" output))
    "\n(The sandbox may have caused this failure.)"))

(def ^:private shell
  {:name "shell" :risk :exec :untrusted? true
   :description "Run a command with /bin/sh in the workspace. Returns the exit code and output. There is no terminal, so commands cannot ask questions."
   :schema (tool/object "command" (tool/string "Shell command" :minLength 1)
                        "timeout_seconds?" (tool/integer "Time limit, 60 by default" 1 1800)
                        "outside_sandbox?" {"type" "boolean" "description" "Run without the sandbox. Needs approval every time."})
   :subject #(get % "command")
   ;; The command has its own limit, so this one only has to be longer.
   :timeout-ms (* 1830 1000)
   :assess (fn [{:keys [config]} {:strs [command outside_sandbox]}]
             (or (some (fn [[why pattern]] (when (re-find pattern command) {:deny (str "the command " why)})) forbidden)
                 (when-let [why (outside-sandbox config outside_sandbox)] {:ask why :always? true})
                 (when (or (str/includes? command ".syzygy") (str/includes? command (str (home/root))))
                   {:ask "touches Syzygy's own files"})))
   :run (fn [{:keys [session cancel config]} {:strs [command timeout_seconds outside_sandbox] :or {timeout_seconds 60}}]
          (let [sandboxed? (and (= :on (sandbox/state config)) (not outside_sandbox))
                {:keys [status exit out err]}
                (process/run! (cond->> ["/bin/sh" "-c" command]
                                sandboxed? (sandbox/wrap config (:workspace session)))
                              {:env (provider/provider-env (System/getenv))
                               :dir (:workspace session) :cancel cancel
                               :timeout-ms (* 1000 timeout_seconds)
                               :max-chars (get-in config [:limits :tool-output-chars])})]
            (str (case status
                   :timeout (str "Stopped after " timeout_seconds " seconds. It may have partly run.")
                   :cancelled "Cancelled. It may have partly run."
                   (str "exit " exit))
                 (when-not (str/blank? out) (str "\n" (str/trim-newline out)))
                 (when-not (str/blank? err) (str "\nstderr:\n" (str/trim-newline err)))
                 (when sandboxed? (sandbox-note config command exit (str out err))))))})

;; Memory and history

(def ^:private memory-save
  {:name "memory_save" :risk :state
   :description "Save one fact for later sessions."
   :schema (tool/object "kind" {"type" "string" "enum" ["preference" "project"]
                                "description" "preference applies everywhere; project only in this workspace"}
                        "content" (tool/string "One short statement of fact" :maxLength memory/max-length))
   :subject #(get % "content")
   :run (fn [{:keys [db session call-id]} {:strs [kind content]}]
          (str "Saved as "
               (memory/save! db {:kind kind :content content :workspace (:workspace session)
                                 :author "agent" :session-id (:id session)
                                 :message-id (:message-id (store/tool-call db call-id))})))})

(def ^:private memory-search
  {:name "memory_search" :risk :read :parallel? true
   :description "Search saved memories by words. Shows where each one came from."
   :schema (tool/object "query" (tool/string "Words to look for" :minLength 1))
   :run (fn [{:keys [db session]} {:strs [query]}]
          (if-let [found (seq (memory/search db (:workspace session) query 20))]
            (str/join "\n" (map memory/line found))
            "No matching memories"))})

(def ^:private memory-forget
  {:name "memory_forget" :risk :admin
   :description "Delete a saved memory for good. Use it when the user asks or when a memory is wrong."
   :schema (tool/object "id" (tool/string "Memory id such as m_1a2b3c"))
   :subject #(get % "id")
   :assess (fn [{:keys [db]} {:strs [id]}]
             (when-let [{:keys [content]} (memory/fetch db id)] {:ask (str "deletes the memory: " content)}))
   :run (fn [{:keys [db]} {:strs [id]}] (memory/delete! db id) (str "Deleted " id))})

(def ^:private session-search
  {:name "session_search" :risk :read :parallel? true
   :description "Search what the user and you said in earlier conversations."
   :schema (tool/object "query" (tool/string "Words to look for" :minLength 1))
   :run (fn [{:keys [db session]} {:strs [query]}]
          (or (seq (memory/search-sessions db {:exclude (:id session)} query)) "No matches"))})

(def all [current-time read-file list-files search-files write-file edit-file shell
          memory-save memory-search memory-forget session-search])
