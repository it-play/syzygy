(ns syzygy.cli-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [syzygy.cli :as cli]
            [syzygy.provider :as provider])
  (:import [java.io StringWriter]))

(defn- invoke [& args]
  (binding [*out* (StringWriter.) *err* (StringWriter.)]
    {:exit (cli/run args) :out (str *out*) :err (str *err*)}))

(deftest usage-and-errors
  (is (str/includes? (:out (invoke)) "syzygy ask"))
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
