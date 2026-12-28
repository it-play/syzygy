(ns syzygy.connect-test
  "Runs the real flow with fake downloads, installers and provider CLIs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.chat :as chat]
            [syzygy.cli :as cli]
            [syzygy.connect :as connect]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.runtime :as runtime]
            [syzygy.store :as store]
            [syzygy.support :as s]
            [syzygy.util :as util]))

(use-fixtures :each s/temp-home)

(defn- connect
  "Connect with typed answers. state holds what the fake CLI reports and is changed by installing and
  signing in. Returns [output or error, the programs that ran]."
  [id state & answers]
  (let [ran (atom [])]
    [(with-out-str
       (with-redefs [provider/inspect (fn [_] @state)
                     process/interactive! (fn [[program & args] env]
                                            (swap! ran conj program)
                                            (is (not-any? #{"ANTHROPIC_API_KEY" "OPENAI_API_KEY"} (keys env)))
                                            (when (= program "curl") (spit (nth args (inc (.indexOf ^java.util.List args "-o"))) "echo"))
                                            (when (contains? #{"sh" "bash"} program)
                                              (is (.isFile (io/file (first args))))
                                              (reset! state {:state :error :problem :login :version "9.0.0" :message "login"}))
                                            0)
                     provider/login! (fn [_] (swap! ran conj :login) (reset! state {:state :ready :version "9.0.0" :message "ok"}) 0)]
         (try (let [code (with-in-str (str/join "\n" answers) (connect/connect! id))] (is (= 0 code)))
              (catch clojure.lang.ExceptionInfo e (println (ex-message e))))))
     @ran]))

(def ^:private missing {:state :error :problem :missing :message "Not installed"})
(def ^:private ready {:state :ready :version "9.0.0" :message "ok"})

(deftest from-nothing-to-ready
  (let [[out ran] (connect "claude" (atom missing) "y")]
    (is (= ["curl" "bash" :login] ran))
    (is (str/includes? out "https://claude.ai/install.sh"))
    (is (str/includes? out "Claude Code 9.0.0 is ready.\nStart with: syzygy\n"))
    (is (= "claude" (:provider (home/config))))
    (is (empty? (.list (home/path "tmp"))))))

(deftest nothing-is-installed-without-a-yes
  (doseq [answers [["n"] [""] []]]
    (let [[out ran] (apply connect "codex" (atom missing) answers)]
      (is (= [] ran))
      (is (str/includes? out "Nothing was installed"))
      (is (nil? (:provider (home/config)))))))

(deftest an-existing-login-is-used-as-it-is
  (let [[_ ran] (connect "claude" (atom ready))]
    (is (= [] ran)))
  (testing "the default only changes when the user agrees"
    (let [[out] (connect "codex" (atom ready) "n")]
      (is (str/includes? out "Start with: syzygy codex"))
      (is (= "claude" (:provider (home/config)))))
    (connect "codex" (atom ready) "y")
    (is (= "codex" (:provider (home/config))))))

(deftest choosing-from-the-list
  (let [[out] (connect nil (atom ready) "2")]
    (is (re-find #"3\) GitHub Copilot +GitHub account. Text only" out))
    (is (= "codex" (:provider (home/config)))))
  (is (str/includes? (first (connect nil (atom ready) "7")) "Choose a provider"))
  (is (str/includes? (first (connect nil (atom ready))) "Choose a provider")))

(deftest problems-that-remain-are-explained
  (is (str/includes? (first (connect "claude" (atom {:state :error :message "Cannot start /x"}))) "Cannot start /x"))
  (with-redefs [connect/install! (fn [_])]
    (is (str/includes? (first (connect "claude" (atom missing) "y")) "was not found"))
    (is (str/includes? (first (connect "copilot" (atom {:state :error :problem :outdated :version "0.1.0" :message "old"}) "y")) "older copilot comes first"))))

(deftest a-cli-outside-the-path-is-found
  (let [file (io/file s/*root* "user" ".local" "bin" "codex")]
    (io/make-parents file)
    (with-redefs [provider/on-path? (constantly false)]
      (is (= ["codex"] (provider/command "codex" [])))
      (spit file "#!/bin/sh\necho 'codex-cli 9.1.0'\n")
      (.setExecutable file true)
      (is (= [(str file)] (provider/command "codex" [])))
      (is (= {:problem :login :version "9.1.0"} (select-keys (provider/inspect "codex") [:problem :version])))
      (is (= :missing (:problem (with-redefs [provider/executable (constantly "/no/such/program")] (provider/inspect "claude"))))))))

(deftest the-default-provider-is-written-into-the-settings
  (doseq [[before after] [[nil "{:provider \"codex\"}\n"]
                          ["{:mode :auto}" "{:provider \"codex\"\n :mode :auto}"]
                          ["{:provider \"claude\" ; mine\n :providers {\"claude\" {:model \"opus\"}}}" "{:provider \"codex\" ; mine\n :providers {\"claude\" {:model \"opus\"}}}"]
                          ["; {:provider nil}\n{:provider nil}" "; {:provider nil}\n{:provider \"codex\"}"]]]
    (let [file (io/file (home/dir) "config.edn")]
      (if before (spit file before) (io/delete-file file true))
      (home/set-setting! :provider "codex")
      (is (= after (slurp file))))))

(deftest commands
  (let [run (fn [& args] (let [err (java.io.StringWriter.)] [(with-out-str (binding [*err* err] (is (number? (cli/run args))))) (str err)]))]
    (is (= (str (util/version) "\n") (first (run "version")) (first (run "--version"))))
    (is (re-matches #"development|\d+\.\d+\.\d+.*" (util/version)))
    (is (str/includes? (second (run "connect" "gemini")) "Choose a provider"))
    (is (thrown-with-msg? Exception #"syzygy connect" (runtime/choose-provider {} nil)))))

(deftest switching-inside-a-conversation
  (let [asked (atom []), ctx (s/ctx :complete (fn [{:keys [provider]}] (swap! asked conj provider) (s/final "ok")))]
    (with-redefs [connect/setup! (fn [id _] (or id "codex"))]
      (binding [*err* (java.io.StringWriter.)]
        (with-out-str (with-in-str "one\n/connect claude\ntwo\n/connect\nthree\n" (chat/run! ctx {:provider "claude" :workspace (str (s/workspace))})))
        (is (str/includes? (str *err*) "new conversation"))))
    (is (= ["claude" "claude" "codex"] @asked))
    (is (= {"claude" 1 "codex" 1} (frequencies (map :provider (store/sessions (:db ctx) {:kinds ["chat"]})))))))

(deftest a-mistyped-provider-does-not-end-the-conversation
  (let [requests (atom []), ctx (s/ctx :complete (fn [r] (swap! requests conj r) (s/final "ok"))), err (java.io.StringWriter.)]
    (binding [*err* err]
      (with-out-str (with-in-str "/connect gemini\nhello\n" (chat/run! ctx {:provider "claude" :workspace (str (s/workspace))}))))
    (is (re-find #"(?s)Syzygy with Claude Code.*Choose a provider: claude, codex, copilot" (str err)))
    (is (= 1 (count @requests)))))

(deftest the-first-start-sets-up-and-goes-on
  (let [steps (atom [])]
    (with-redefs [util/terminal? (constantly true)
                  connect/setup! (fn [id _] (swap! steps conj [:setup id]) (home/set-setting! :provider "codex") "codex")
                  chat/run! (fn [_ options] (swap! steps conj [:chat (:provider options)]) 0)]
      (is (= 0 (cli/run []) (cli/run []) (cli/run ["claude"]))))
    (is (= [[:setup nil] [:chat "codex"] [:chat "codex"] [:chat "claude"]] @steps))))
