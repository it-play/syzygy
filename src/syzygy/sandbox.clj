(ns syzygy.sandbox
  "Runs shell commands under the macOS sandbox, so that an approved command cannot do more than it
  appears to. Inside it a command can
    write  only in the workspace, temporary directories and the paths in :sandbox :write
    read   everything except Syzygy's own files and known credentials
    reach  no other process and, by default, no network
  Files that make other programs run code, such as Git hooks and shell profiles, stay read-only
  even in the workspace.

  What it cannot stop: a command may write a script that someone runs later, and macOS lets it read
  the arguments and environment of the user's other processes whatever the profile says."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home])
  (:import [java.io File]))

(def ^:private program "/usr/bin/sandbox-exec")

(def ^:private base "(version 1)
(deny default)
(allow process-exec process-fork file-map-executable)
(allow signal process-info* (target same-sandbox))
(allow sysctl-read)
(allow sysctl-write (sysctl-name \"kern.grade_cputype\"))
(allow ipc-posix-sem pseudo-tty)
(allow mach-lookup
  (global-name \"com.apple.system.opendirectoryd.libinfo\")
  (global-name \"com.apple.system.opendirectoryd.membership\")
  (global-name \"com.apple.bsd.dirhelper\")
  (global-name \"com.apple.system.notification_center\")
  (global-name \"com.apple.system.logger\")
  (global-name \"com.apple.logd\"))
(allow file-read*)
(allow file-write-data file-ioctl
  (literal \"/dev/null\") (literal \"/dev/zero\") (literal \"/dev/tty\") (literal \"/dev/ptmx\")
  (literal \"/dev/dtracehelper\") (subpath \"/dev/fd\") (regex #\"^/dev/ttys[0-9]+$\"))
")

(def ^:private network
  ;; Unix sockets stay closed. They lead to programs outside the sandbox, such as tmux or Docker.
  {:none ""
   :local "(allow network-outbound (remote ip \"localhost:*\"))
(allow network-bind network-inbound (local ip \"localhost:*\"))
"
   :all "(allow network-outbound (remote ip) (literal \"/private/var/run/mDNSResponder\"))
(allow network-bind network-inbound (local ip))
(allow system-socket (require-all (socket-domain AF_SYSTEM) (socket-protocol 2)))
(allow mach-lookup
  (global-name \"com.apple.TrustEvaluationAgent\") (global-name \"com.apple.trustd\")
  (global-name \"com.apple.trustd.agent\") (global-name \"com.apple.networkd\")
  (global-name \"com.apple.SystemConfiguration.configd\") (global-name \"com.apple.SystemConfiguration.DNSConfiguration\"))
"})

(def ^:private credentials
  "Paths under the user's home directory."
  [".ssh" ".gnupg" ".aws" ".azure" ".kube" ".docker/config.json" ".config/gh" ".config/gcloud" ".netrc" ".npmrc"
   ".pypirc" ".pgpass" ".git-credentials" ".claude/.credentials.json" ".codex/auth.json" ".copilot" "Library/Keychains"])

(defn- any-case
  "Make a pattern ignore case, because the file system usually does."
  [pattern]
  (str/replace pattern #"(?<!\\)[a-zA-Z]" #(str "[" (str/lower-case %) (str/upper-case %) "]")))

(def ^:private read-only-names
  (map any-case
       ["/\\.git(/(modules/.+/|worktrees/.+/)?(config|config\\.worktree|commondir|hooks)(/.*)?)?$"
        "/(\\.syzygy|AGENTS|CLAUDE)\\.md$"
        "/\\.(agents|claude|codex)(/.*)?$"
        "/\\.((zsh|bash)(rc|env|_profile|_login)|z?profile|zlogin|gitconfig)$"
        "/Library/LaunchAgents(/.*)?$"]))

(defn- quoted [text] (str "\"" (str/escape (str text) {\" "\\\"", \\ "\\\\"}) "\""))

(defn- clause [action filters] (when (seq filters) (str "(" action " " (str/join " " filters) ")\n")))

(defn- subpaths [paths] (map #(str "(subpath " (quoted %) ")") paths))

(defn- expand ^File [path]
  (.getCanonicalFile (io/file (str/replace-first path #"^~(?=/|$)" (str/re-quote-replacement (System/getProperty "user.home"))))))

(defn temp-dirs [] (map expand (remove nil? ["/tmp" (or (System/getenv "TMPDIR") (System/getProperty "java.io.tmpdir"))])))

(defn- profile [{:keys [write] network-access :network} workspace]
  (let [workspace (expand (str workspace))
        ;; Commits from a subdirectory or a worktree write to the .git directory of the repository.
        roots (distinct [workspace (home/project-root workspace) (home/repository workspace)])
        git (io/file (last roots) ".git")
        writable (concat [workspace] (when (.isDirectory git) [git]) (temp-dirs) (map expand write))
        user-home (System/getProperty "user.home")]
    ;; The last matching rule wins.
    (str base (network network-access)
         (clause "allow file-write*" (subpaths writable))
         (clause "deny file-write*" (for [dir roots, pattern read-only-names]
                                      (str "(require-all (subpath " (quoted dir) ") (regex #\"" pattern "\"))")))
         (clause "deny file-read* file-write*" (subpaths (cons (home/root) (map #(expand (str user-home "/" %)) credentials)))))))

(defn state
  "Returns :on, :off or :missing. The last one means it is wanted but this system has none."
  [config]
  (cond (not (get-in config [:sandbox :enabled])) :off
        (.canExecute (io/file program)) :on
        :else :missing))

(defn wrap
  "The command line that runs argv inside the sandbox."
  [config workspace argv]
  (into [program "-p" (profile (:sandbox config) workspace)] argv))

(defn explain
  "What the model needs to know, or nil when there is no sandbox."
  [{:keys [sandbox] :as config}]
  (when (= :on (state config))
    (str "Shell commands run in a sandbox. They can change files only in the workspace"
         (when (seq (:write sandbox)) (str ", in " (str/join ", " (:write sandbox))))
         " and in temporary directories, cannot read credentials, and "
         (case (:network sandbox) :none "have no network access" :local "can only connect to this computer" :all "can use the network")
         ". Git configuration, hooks and instruction files such as AGENTS.md are read-only there. "
         "If a command fails for one of these reasons, say so and request it again with outside_sandbox set to true. The user decides each time, so do not use it as the first attempt unless the command clearly cannot work inside.")))
