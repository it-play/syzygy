(ns syzygy.provider-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.support :as s])
  (:import [java.nio.file Files]))

(use-fixtures :each s/temp-home)

(defn- fake-probe [[_ & args] _env _input _timeout]
  (case (vec args)
    ["--version"] {:exit 0 :out "CLI 1.2.3"}
    ["--safe-mode" "auth" "status" "--json"]
    {:exit 0 :out "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"email\":\"private\"}"}
    ["login" "status"] {:exit 0 :out "" :err "Logged in using ChatGPT\n"}))

(deftest diagnostics-redact-account-data
  (with-redefs [process/capture! fake-probe]
    (let [claude (provider/inspect "claude")]
      (is (= :ready (:state claude)))
      (is (not (str/includes? (pr-str claude) "private"))))
    (is (= :ready (:state (provider/inspect "codex"))))
    (is (= :unchecked (:state (provider/inspect "copilot"))))))

(deftest unavailable-and-incompatible-clis
  (with-redefs [process/capture! (fn [& _] (throw (java.io.IOException. "not installed")))]
    (is (= :error (:state (provider/inspect "claude")))))
  (with-redefs [process/capture! (constantly {:exit 0 :out "0.0.330"})]
    (is (= :error (:state (provider/inspect "copilot")))))
  (is (thrown? IllegalArgumentException (provider/inspect "other"))))

(deftest stop-before-asking-with-api-auth
  (doseq [[id auth] [["codex" {:out "" :err "Logged in using an API key"}]
                     ["claude" {:out "{\"loggedIn\":true,\"authMethod\":\"api_key\"}"}]
                     ["claude" {:out "invalid json"}]]]
    (with-redefs [process/capture! (fn [argv _ input _]
                                    (is (nil? input))
                                    (if (= "--version" (second argv))
                                      {:exit 0 :out "1.2.3"}
                                      (assoc auth :exit 0)))]
      (is (= 1 (:exit (provider/ask! id "hello")))))))

(deftest send-prompt-through-stdin
  (let [prompt "--help $(echo hi)\n안녕하세요"]
    (with-redefs [process/capture! (fn [argv env input timeout]
                                    (if input
                                      (do
                                        (is (= prompt input))
                                        (is (not-any? #{prompt "--allow-all-tools"
                                                        "--dangerously-skip-permissions"
                                                        "--dangerously-bypass-approvals-and-sandbox"}
                                                      argv))
                                        {:exit 0 :out "response"})
                                      (fake-probe argv env input timeout)))]
      (doseq [id (keys provider/providers)]
        (is (= "response" (:out (provider/ask! id prompt))))))))

(deftest a-single-question-uses-the-chosen-model-and-effort
  (home/set-setting! :providers "codex" :model "gpt-x")
  (home/set-setting! :providers "codex" :effort "high")
  (let [seen (atom {})]
    (with-redefs [process/capture! (fn [argv env input timeout]
                                    (if input
                                      (do (swap! seen assoc input argv) {:exit 0 :out "ok"})
                                      (fake-probe argv env input timeout)))]
      (doseq [id ["codex" "copilot"]] (provider/ask! id id)))
    (is (= ["--model" "gpt-x" "-c" "model_reasoning_effort=\"high\"" "-"] (take-last 5 (@seen "codex"))))
    (is (= ["--model" "auto"] (take-last 2 (@seen "copilot"))))))

(deftest copilot-records-its-conversation-in-a-folder-that-disappears
  (let [login (io/file s/*root* "user" ".copilot" "config.json"), used (atom nil)]
    (io/make-parents login)
    (spit login "{}")
    (with-redefs [process/capture! (fn [argv env input timeout]
                                    (if-not input
                                      (fake-probe argv env input timeout)
                                      (let [dir (get env "COPILOT_HOME")]
                                        (reset! used dir)
                                        (is (Files/isSymbolicLink (.toPath (io/file dir "config.json"))))
                                        (spit (io/file dir "session.db") input)
                                        {:exit 0 :out "ok"})))]
      (provider/ask! "copilot" "비밀")
      (is (not (.exists (io/file @used))))
      (is (= "{}" (slurp login)) "the login itself stays")
      (is (empty? (.list (home/path "tmp")))))))

(deftest login-delegates-to-official-clis
  (with-redefs [process/interactive! (fn [argv _] (vec (rest argv)))]
    (is (= ["auth" "login" "--claudeai"] (provider/login! "claude")))
    (is (= ["login"] (provider/login! "codex")))
    (is (= ["login"] (provider/login! "copilot")))))

(deftest strip-environment-overrides
  (let [env {"HOME" "/home/test" "PATH" "/bin" "CODEX_HOME" "/custom"}
        overrides ["ANTHROPIC_API_KEY" "CLAUDE_CODE_USE_BEDROCK" "OPENAI_API_KEY"
                   "CODEX_API_KEY" "COPILOT_PROVIDER_BASE_URL" "COPILOT_PROVIDER_API_KEY"
                   "COPILOT_ALLOW_ALL" "GH_TOKEN" "GITHUB_TOKEN"]]
    (is (= env (provider/provider-env (merge env (zipmap overrides (repeat "test"))))))))
