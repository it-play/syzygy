(ns syzygy.question-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing use-fixtures]]
            [syzygy.agent :as agent]
            [syzygy.chat :as chat]
            [syzygy.commands :as commands]
            [syzygy.question :as question]
            [syzygy.runtime :as runtime]
            [syzygy.store :as store]
            [syzygy.support :as s]))

(use-fixtures :each s/temp-home)

(def ^:private questions
  [{"question" "Which color?" "options" [{"label" "Red"} {"label" "Blue" "description" "calm"}]}
   {"question" "Which parts?" "multiple" true "options" [{"label" "A"} {"label" "B"} {"label" "C"}]}
   {"question" "Name?"}])

(deftest typed-answers
  (are [question text expected] (= expected (question/parse-answer (nth questions question) text))
    0 "2" {"status" "answered" "chosen" ["Blue"]}
    0 " 초록 " {"status" "answered" "text" "초록"}
    0 "" {"status" "skipped"}
    1 "3, 1" {"status" "answered" "chosen" ["C" "A"]}
    2 "42" {"status" "answered" "text" "42"})
  (is (thrown? Exception (question/parse-answer (first questions) "3")))
  (is (thrown? Exception (question/parse-answer (first questions) "1 2"))))

(defn- asking [& {:as extra}]
  (let [requests (atom [])]
    [requests (merge (s/ctx :complete (s/scripted requests (s/calls "ask_user" {"questions" questions}) (s/final "ok"))) extra)]))

(deftest answers-from-the-terminal-reach-the-model
  (let [[requests ctx] (asking :approve (chat/approver))]
    (binding [*err* (java.io.StringWriter.)]
      (with-in-str "9\n2\n1,3\n\n" (s/turn! ctx (s/session! ctx) "go"))
      (is (str/includes? (str *err*) "2) Blue - calm")))
    (let [text (last (:blocks (last @requests)))]
      (is (str/includes? text "Answer: Blue"))
      (is (str/includes? text "Answer: A; C"))
      (is (str/includes? text "The user skipped this"))))
  (testing "leaving ends the turn"
    (let [[_ ctx] (asking :approve (chat/approver))]
      (binding [*err* (java.io.StringWriter.)]
        (is (= :cancelled (:status (with-in-str "" (s/turn! ctx (s/session! ctx) "go")))))))))

(deftest a-question-waits-for-an-answer-from-elsewhere
  (let [[requests {:keys [db] :as ctx}] (asking :approve runtime/defer-all)
        id (s/session! ctx)]
    (is (= :awaiting (:status (s/turn! ctx id "go"))))
    (is (empty? (store/awaiting-calls db)))
    (let [[{call :id}] (store/awaiting-questions db)
          answers [{"status" "answered" "chosen" ["Red"]} {"status" "skipped"} {"status" "answered" "text" "솔"}]]
      (is (thrown-with-msg? Exception #"is a question" (agent/resolve-approval! ctx call {:decision :approve})))
      (doseq [bad [[] (assoc-in answers [0 "chosen"] ["Green"]) (assoc-in answers [0 "chosen"] ["Red" "Blue"])
                   (assoc answers 2 {"status" "answered"}) "text"]]
        (is (thrown? clojure.lang.ExceptionInfo (agent/answer-question! ctx call bad "x"))))
      (binding [*out* (java.io.StringWriter.)] (commands/run-command "answer" [call "1" "" "솔"]))
      (is (thrown-with-msg? Exception #"No question" (agent/answer-question! ctx call answers "x")) "only once")
      (is (= :done (:status (agent/resume-turn! ctx id))))
      (is (re-find #"(?s)Answer: Red.*skipped.*Answer: 솔" (last (:blocks (last @requests))))))))

(deftest nobody-to-ask
  (let [[requests ctx] (asking :approve runtime/unattended)]
    (is (= :done (:status (s/turn! ctx (s/session! ctx) "go"))))
    (is (str/includes? (last (:blocks (last @requests))) "Nobody is available to answer"))))
