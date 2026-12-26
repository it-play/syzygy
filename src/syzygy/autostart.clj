(ns syzygy.autostart
  "Starts the daemon at login through launchd. The setting is :daemon {:autostart true} in
  config.edn; the launchd file only follows it. The file is written when the setting is switched and
  whenever the daemon starts. If the setting was turned off by hand, the daemon that starts at the
  next login removes the file and exits."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home]
            [syzygy.util :as util])
  (:import [java.io File]))

(defn- directory [] (io/file (System/getProperty "user.home") "Library" "LaunchAgents"))

(defn- label
  "Each Syzygy home has its own daemon, so it also needs its own label."
  []
  (let [default (.getCanonicalFile (io/file (System/getProperty "user.home") ".syzygy"))]
    (cond-> "syzygy.daemon" (not= default (home/root)) (str "." (subs (util/sha256 (str (home/root))) 0 8)))))

(defn agent-file ^File [] (io/file (directory) (str (label) ".plist")))

(defn supported? [] (str/starts-with? (System/getProperty "os.name") "Mac"))

(def ^:private passed-on
  "launchd starts programs with almost no environment. API keys are not passed on."
  ["PATH" "LANG" "LC_ALL" "JAVA_HOME" "SYZYGY_CLAUDE_BIN" "SYZYGY_CODEX_BIN" "SYZYGY_COPILOT_BIN"])

(defn- escape [text] (str/escape (str text) {\& "&amp;" \< "&lt;" \> "&gt;"}))

(defn- plist [argv env log-file]
  (let [string #(str "<string>" (escape %) "</string>")]
    (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
         "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
         "<plist version=\"1.0\">\n<dict>\n"
         "  <key>Label</key>" (string (label)) "\n"
         "  <key>ProgramArguments</key>\n  <array>\n"
         (str/join (map #(str "    " (string %) "\n") argv)) "  </array>\n"
         "  <key>EnvironmentVariables</key>\n  <dict>\n"
         (str/join (for [[k v] (sort env)] (str "    <key>" k "</key>" (string v) "\n"))) "  </dict>\n"
         "  <key>RunAtLoad</key><true/>\n"
         "  <key>StandardOutPath</key>" (string log-file) "\n"
         "  <key>StandardErrorPath</key>" (string log-file) "\n"
         "</dict>\n</plist>\n")))

(defn sync!
  "Make the launchd file match the setting. argv starts the daemon."
  [config argv log-file]
  (let [file (agent-file)]
    (cond
      (not (get-in config [:daemon :autostart])) (io/delete-file file true)
      (supported?)
      (let [text (plist argv (assoc (select-keys (into {} (System/getenv)) passed-on) "SYZYGY_HOME" (str (home/root)))
                        log-file)]
        (when-not (and (.isFile file) (= text (slurp file)))
          (.mkdirs (.getParentFile file))
          (home/write-private! file text))))))

(defn set! [on?]
  (when (and on? (not (supported?))) (util/fail! "Starting at login is only supported on macOS"))
  (home/set-setting! :daemon :autostart on?))
