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
  {"claude"  {:login ["auth" "login" "--claudeai"]
              :status ["--safe-mode" "auth" "status" "--json"]
              :account? claude-account?
              :account "Claude.ai"
              :ask ["--print" "--safe-mode" "--tools" "" "--no-session-persistence"
                    "--output-format" "text"]}
   "codex"   {:login ["login"]
              :status ["login" "status"]
              :account? chatgpt-account?
              :account "ChatGPT"
              :ask ["exec" "--ignore-user-config" "--sandbox" "read-only"
                    "--ephemeral" "--skip-git-repo-check" "-"]}
   "copilot" {:login ["login"]
              :ask ["--silent" "--no-ask-user" "--no-auto-update" "--model" "auto"
                    "--no-custom-instructions" "--disable-builtin-mcps"
                    "--deny-tool" "shell" "write" "--no-color"]}})

(defn- executable [id]
  (let [local (io/file (System/getProperty "user.home")
                       ".local/share/syzygy/copilot/node_modules/.bin/copilot")]
    (or (System/getenv (str "SYZYGY_" (str/upper-case id) "_BIN"))
        (when (and (= id "copilot") (.canExecute local)) (.getPath local))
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
  "Return only display-safe information. Never return the CLI's raw auth output."
  [id]
  (try
    (let [{:keys [exit out]} (probe id ["--version"])
          version (re-find #"\d+\.\d+\.\d+" out)
          {:keys [status account? account]} (providers id)]
      (cond
        (or (not (zero? exit)) (nil? version))
        {:state :error :message "Could not read CLI version"}

        (and (= "copilot" id) (str/starts-with? version "0."))
        {:state :error :version version :message "Upgrade Copilot CLI to 1.x"}

        (nil? status)
        {:state :unchecked :version version :message "Login checked by Copilot at request time"}

        :else
        (let [auth (probe id status)]
          (if (and (zero? (:exit auth)) (account? auth))
            {:state :ready :version version :message (str "Signed in with " account)}
            {:state :error :version version
             :message (str "Could not verify " account " login. Run syzygy login " id)}))))
    (catch IOException _
      {:state :error :message (str "Cannot start " id ". Check installation and PATH")})))

(defn login! [id]
  (process/interactive! (command id (:login (providers id))) (provider-env (System/getenv))))

(defn ask! [id prompt]
  (let [{:keys [state message]} (inspect id)]
    (if (= :error state)
      {:exit 1 :err message}
      (let [run (fn [env] (process/capture! (command id (:ask (providers id))) (merge (provider-env (System/getenv)) env) prompt 300))]
        (if (= id "copilot") (home/with-temp-dir #(run (private-home id %))) (run nil))))))
