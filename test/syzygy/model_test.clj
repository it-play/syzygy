(ns syzygy.model-test
  "Runs the provider code against small shell scripts that stand in for the CLIs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.cancel :as cancel]
            [syzygy.model :as model]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.support :as s]
            [syzygy.util :as util]))

(use-fixtures :each s/temp-home)

(defn- ask
  "Run a request against a fake CLI that records its input and prints the given lines."
  [id lines & {:keys [exit stderr] :as options}]
  (let [out (io/file s/*root* "out"), script (io/file s/*root* "cli")
        seen (io/file s/*root* "seen")]
    (spit out (str (str/join "\n" (map #(if (string? %) % (util/to-json %)) lines)) "\n"))
    (spit script (str "#!/bin/sh\npwd > " seen ".pwd\nprintf '%s\\n' \"$@\" > " seen ".args\ncat > " seen ".in\n"
                      "cat " out "\n" (when stderr (str "echo '" stderr "' >&2\n")) "exit " (or exit 0) "\n"))
    (.setExecutable script true)
    (with-redefs [provider/inspect (constantly {:state :ready})
                  provider/command (fn [_ args] (into [(str script)] args))]
      (assoc (model/complete! (merge {:provider id :system "SYSTEM 비밀" :blocks ["첫 블록\n둘째 줄" "second"] :timeout-ms 10000}
                                     (dissoc options :exit :stderr)))
             :args (slurp (str seen ".args")) :in (slurp (str seen ".in")) :pwd (str/trim (slurp (str seen ".pwd")))))))

(defn- claude-result [reply & [extra]]
  (merge {:type "result" :subtype "success" :is_error false :structured_output reply
          :usage {:input_tokens 2 :cache_creation_input_tokens 10 :cache_read_input_tokens 100 :output_tokens 5}} extra))

(deftest claude-streams-text-and-returns-calls
  (let [deltas (atom [])
        chunk (fn [text] {:type "stream_event" :event {:delta {:type "input_json_delta" :partial_json text}}})
        reply {:kind "tool_calls" :text "좋아 \"ok\" 😀\n" :calls [{:name "current_time" :arguments "{\"zone\":\"UTC\"}"}]}
        {:keys [type calls usage args in pwd]}
        (ask "claude" ["not json" (chunk "{\"kind\":\"tool_calls\",\"te") (chunk "xt\": \"좋아 \\") (chunk "\"ok\\\" \\ud83d") (chunk "\\ude00\\")
                       (chunk "n\",\"calls\":[{\"text\":\"x\"") (claude-result reply)]
             :on-delta #(swap! deltas conj %))]
    (is (= :tool-calls type))
    (is (= [{:name "current_time" :args {"zone" "UTC"}}] calls))
    (is (= (:text reply) (str/join @deltas)))
    (is (= {:input 112 :cached 100 :output 5} usage))
    (is (= ["첫 블록\n둘째 줄" "second"] (map #(get % "text") (get-in (util/from-json in) ["message" "content"]))))
    (is (str/includes? args "--tools\n\n"))
    (is (not (str/includes? args "비밀")) "the prompt is not visible in the process list")
    (is (str/ends-with? pwd "/empty"))))

(deftest codex-replies-and-reconnects
  (let [reply (util/to-json {:kind "final" :text "done" :calls []})
        lines [{:type "error" :message "Reconnecting... 1/5"}
               {:type "item.completed" :item {:type "agent_message" :text reply}}
               {:type "turn.completed" :usage {:input_tokens 9 :cached_input_tokens 4 :output_tokens 1}}]
        {:keys [type text usage args in]} (ask "codex" lines)]
    (is (= [:final "done" {:input 9 :cached 4 :output 1}] [type text usage]))
    (is (= "첫 블록\n둘째 줄\n\nsecond" in))
    (is (every? #(str/includes? args %) ["--ephemeral" "read-only" "shell_tool"])))
  (is (= :invalid-reply (:error (ask "codex" [{:type "item.completed" :item {:type "agent_message" :text "plain"}}])))))

(deftest copilot-text-is-only-text
  (let [json (util/to-json {:kind "tool_calls" :text "" :calls [{:name "shell" :arguments "{}"}]})
        {:keys [type text args]} (ask "copilot" [{:type "assistant.message" :data {:content json}} {:type "result" :exitCode 0}])]
    (is (= [:final json] [type text]))
    (is (str/includes? args "--deny-tool\nshell\nwrite\nread"))))

(deftest model-and-effort-reach-the-cli
  (let [args (fn [id options] (:args (apply ask id [] (mapcat identity options))))]
    (is (str/includes? (args "claude" {:model "opus" :effort "high"}) "--model\nopus\n--effort\nhigh\n"))
    (is (str/includes? (args "codex" {:model "gpt-x" :effort "high"}) "--model\ngpt-x\n-c\nmodel_reasoning_effort=\"high\"\n-\n"))
    (is (str/includes? (args "copilot" {:effort "high"}) "--model\nauto\n--reasoning-effort\nhigh\n"))
    (is (not (re-find #"--model|effort" (args "claude" {}))) "what is not chosen is left to the CLI")))

(deftest codex-lists-its-models
  (with-redefs [process/capture! (constantly {:exit 0 :out (util/to-json {:models [{:slug "a" :visibility "list" :supported_reasoning_levels [{:effort "low"} {:effort "high"}]}
                                                                                   {:slug "b" :visibility "hide" :supported_reasoning_levels [{:effort "ultra"}]}]})})]
    (let [offered (model/offers "codex")]
      (is (= ["a"] (map :name (:models offered))))
      (is (= ["low" "high"] (model/levels offered "a") (model/levels offered nil) (model/levels offered "other")))))
  (with-redefs [process/capture! (fn [& _] (throw (java.io.IOException. "missing")))]
    (is (= {:models [] :levels []} (model/offers "codex")))))

(deftest failures-are-classified
  (is (= :usage-limit (:error (ask "claude" [(claude-result nil {:is_error true :result "You've hit your limit · resets 5pm"})] :exit 1))))
  (is (= :auth (:error (ask "claude" [(claude-result nil {:is_error true :result "Not logged in · Please run /login"})] :exit 1))))
  (is (= :unsupported-option (:error (ask "claude" [] :exit 1 :stderr "error: unknown option --json-schema"))))
  (is (= :network (:error (ask "codex" [{:type "turn.failed" :error {:message "stream disconnected: connection reset"}}] :exit 1))))
  (is (= :provider (:error (ask "codex" [] :exit 3))))
  (is (= :invalid-reply (:error (ask "claude" [(claude-result {:kind "tool_calls" :text "" :calls []})]))))
  (with-redefs [provider/inspect (constantly {:state :error :message "Run syzygy login claude"})
                provider/command (fn [& _] (throw (Exception. "must not start")))]
    (swap! @#'model/ready empty)
    (is (= {:type :error :error :auth :message "Run syzygy login claude"}
           (model/complete! {:provider "claude" :system "" :blocks []})))))

(deftest a-stuck-cli-is-stopped
  (with-redefs [provider/inspect (constantly {:state :ready})
                provider/command (constantly ["/bin/sh" "-c" "sleep 30"])]
    (is (= :timeout (:error (model/complete! {:provider "codex" :system "" :blocks ["x"] :timeout-ms 200}))))
    (let [token (cancel/token), reply (future (model/complete! {:provider "codex" :system "" :blocks ["x"] :cancel token}))]
      (Thread/sleep 200)
      (cancel/cancel! token :user)
      (is (= :cancelled (:error (deref reply 5000 nil))))))
  (testing "temporary files are removed"
    (is (empty? (.listFiles (io/file s/*root* "home" "tmp"))))))
