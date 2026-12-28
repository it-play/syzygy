(ns syzygy.cli-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [syzygy.cli :as cli]
            [syzygy.commands :as commands]
            [syzygy.provider :as provider]
            [syzygy.util :as util])
  (:import [java.io StringWriter]))

(defn- invoke [& args]
  (binding [*out* (StringWriter.) *err* (StringWriter.)]
    {:exit (cli/run args) :out (str *out*) :err (str *err*)}))

(deftest a-conversation-opens-without-a-command
  (let [opened (atom [])]
    (with-redefs [commands/run-command (fn [command args] (swap! opened conj [command (vec args)]) 0)
                  util/terminal? (constantly true)]
      (doseq [args [[] ["codex"] ["--resume" "s_1"] ["claude" "--worktree"]]] (is (= 0 (:exit (apply invoke args)))))
      (is (str/includes? (:out (invoke "--help")) "syzygy ask")))
    (is (= [["chat" []] ["chat" ["codex"]] ["chat" ["--resume" "s_1"]] ["chat" ["claude" "--worktree"]]] @opened))))

(deftest usage-and-errors
  (with-redefs [util/terminal? (constantly false)]
    (is (str/includes? (:out (invoke)) "syzygy ask")))
  (doseq [args [["unknown"] ["doctor" "unknown"] ["login" "codex" "extra"]
                ["ask"] ["ask" "claude"] ["ask" "copilot" "  "]]]
    (let [{:keys [exit out err]} (apply invoke args)]
      (is (= 2 exit))
      (is (empty? out))
      (is (seq err)))))

(deftest doctor-reports-each-provider
  (with-redefs [provider/inspect (fn [id] {:state (if (= id "codex") :error :ready)
                                         :message "test"})]
    (is (= 1 (:exit (invoke "doctor"))))
    (is (= 0 (:exit (invoke "doctor" "claude"))))
    (is (str/includes? (:out (invoke "doctor" "codex")) "ERROR"))))

(deftest ask-preserves-piped-text-and-separates-errors
  (with-redefs [provider/ask! (fn [id prompt]
                               (if (= id "codex")
                                 {:exit 0 :out prompt :err "internal progress"}
                                 {:exit 7 :err "login needed"}))]
    (is (= {:exit 0 :out "hello world\n" :err ""}
           (invoke "ask" "codex" "hello" "world")))
    (is (= {:exit 0 :out "첫 줄\n--second\n" :err ""}
           (with-in-str "첫 줄\n--second\n" (invoke "ask" "codex" "-"))))
    (is (= 2 (:exit (with-in-str "" (invoke "ask" "codex" "-")))))
    (is (= {:exit 7 :out "" :err "login needed\n"}
           (invoke "ask" "claude" "hello")))))
