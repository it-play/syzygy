(ns syzygy.provider
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home]
            [syzygy.process :as process])
  (:import [java.io File IOException]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- claude-account? [{:keys [out]}]
  (try
    (let [status (json/read-str out)]
      (and (true? (get status "loggedIn"))
           (= "claude.ai" (get status "authMethod"))))
    (catch Exception _ false)))

(defn- chatgpt-account? [{:keys [out err]}]
  ;; Codex currently reports login status on stderr.
  (some #(re-find #"(?im)^Logged in using ChatGPT\b" %) [out err]))

(def providers
  {"claude"  {:name "Claude Code"
              :login ["auth" "login" "--claudeai"]
              :status ["--safe-mode" "auth" "status" "--json"]
              :account? claude-account?
              :account "Claude.ai"
              :ask ["--print" "--safe-mode" "--tools" "" "--no-session-persistence"
                    "--output-format" "text"]}
   "codex"   {:name "Codex"
              :login ["login"]
              :status ["login" "status"]
              :account? chatgpt-account?
              :account "ChatGPT"
              :ask ["exec" "--ignore-user-config" "--sandbox" "read-only"
                    "--ephemeral" "--skip-git-repo-check"]}
   "copilot" {:name "GitHub Copilot"
              :login ["login"]
              :account "GitHub"
              :ask ["--silent" "--no-ask-user" "--no-auto-update"
                    "--no-custom-instructions" "--disable-builtin-mcps"
                    "--deny-tool" "shell" "write" "--no-color"]}})

(defn choice-args
  "The arguments for a chosen :model and :effort. What is not chosen is left to the CLI."
  [id {:keys [model effort]}]
  (let [model (or model (when (= id "copilot") "auto"))]
    (cond-> []
      model (conj "--model" model)
      effort (into (case id
                     "claude" ["--effort" effort]
                     "codex" ["-c" (str "model_reasoning_effort=" (json/write-str effort))]
                     "copilot" ["--reasoning-effort" effort])))))

(defn- override [id] (System/getenv (str "SYZYGY_" (str/upper-case id) "_BIN")))

(defn- on-path? [id]
  (some #(let [file (io/file % id)] (and (.isFile file) (.canExecute file)))
        (remove str/blank? (str/split (or (System/getenv "PATH") "") (re-pattern File/pathSeparator)))))

(defn- executable [id]
  (let [below-home #(let [file (io/file (System/getProperty "user.home") %)] (when (.canExecute file) (.getPath file)))]
    (or (override id)
        (when (= id "copilot") (below-home ".local/share/syzygy/copilot/node_modules/.bin/copilot"))
        ;; The official installers use this folder. It is not always on the PATH.
        (when-not (on-path? id) (below-home (str ".local/bin/" id)))
        id)))

(def ^:private override-key
  #"(?x)^(ANTHROPIC_.*
          |OPENAI_.*
          |CODEX_API_KEY
          |CLAUDE_CODE_(OAUTH_TOKEN|USE_.*)
          |COPILOT_(PROVIDER.*|MODEL|ALLOW_ALL|ASSISTED_APPROVAL|GITHUB_TOKEN)
          |GITHUB_TOKEN|GH_TOKEN)$")

(defn provider-env
  "Keep credentials in the official CLIs. Drop inherited API and BYOK overrides."
  [env]
  (into {} (remove (fn [[k _]] (re-matches override-key k))) env))

(defn private-home
  "Copilot always records its conversations. A temporary home makes them disappear with it. The link
  keeps a login that is stored there in plain text; otherwise it is in the system keychain."
  [id ^File temp]
  (when (= id "copilot")
    (let [dir (io/file temp "copilot")
          config (io/file (or (System/getenv "COPILOT_HOME") (io/file (System/getProperty "user.home") ".copilot")) "config.json")]
      (.mkdirs dir)
      (when (.isFile config)
        (Files/createSymbolicLink (.toPath (io/file dir "config.json")) (.toPath config) (make-array FileAttribute 0)))
      {"COPILOT_HOME" (str dir)})))

(defn command [id args]
  (when-not (contains? providers id)
    (throw (IllegalArgumentException. "Unknown provider")))
  (into [(executable id)] args))

(defn- probe [id args]
  (process/capture! (command id args) (provider-env (System/getenv)) nil 10))

(defn inspect
  "Return only display-safe information. Never return the CLI's raw auth output. :problem names what
  syzygy.connect can solve: :missing, :outdated or :login."
  [id]
  (try
    (let [{:keys [exit out]} (probe id ["--version"])
          version (re-find #"\d+\.\d+\.\d+" out)
          {:keys [status account? account]} (providers id)]
      (cond
        (or (not (zero? exit)) (nil? version))
        {:state :error :message "Could not read CLI version"}

        (and (= "copilot" id) (str/starts-with? version "0."))
        {:state :error :problem :outdated :version version :message "Needs Copilot CLI 1.x. Run syzygy connect copilot"}

        (nil? status)
        {:state :unchecked :version version :message "Login checked by Copilot at request time"}

        :else
        (let [auth (probe id status)]
          (if (and (zero? (:exit auth)) (account? auth))
            {:state :ready :version version :message (str "Signed in with " account)}
            {:state :error :problem :login :version version
             :message (str "Could not verify " account " login. Run syzygy login " id)}))))
    (catch IOException _
      (if-let [file (override id)]
        {:state :error :message (str "Cannot start " file ". Check SYZYGY_" (str/upper-case id) "_BIN")}
        {:state :error :problem :missing :message (str "Not installed. Run syzygy connect " id)}))))

(defn login! [id]
  (process/interactive! (command id (:login (providers id))) (provider-env (System/getenv))))

(defn ask! [id prompt]
  (let [{:keys [state message]} (inspect id)]
    (if (= :error state)
      {:exit 1 :err message}
      (let [args (cond-> (into (:ask (providers id)) (choice-args id (get-in (home/config) [:providers id])))
                   (= id "codex") (conj "-"))
            run (fn [env] (process/capture! (command id args) (merge (provider-env (System/getenv)) env) prompt 300))]
        (if (= id "copilot") (home/with-temp-dir #(run (private-home id %))) (run nil))))))
