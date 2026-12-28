(ns syzygy.tui-test
  "Keys, text width, Markdown and the interface as a whole on a terminal that the test controls."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.cancel :as cancel]
            [syzygy.chat :as chat]
            [syzygy.markdown :as markdown]
            [syzygy.model :as model]
            [syzygy.runtime :as runtime]
            [syzygy.support :as s]
            [syzygy.terminal :as terminal]
            [syzygy.tool :as tool]
            [syzygy.tui :as tui])
  (:import [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(use-fixtures :each s/temp-home)

(defn- plain [line] (str/join (map second line)))

(deftest text-is-as-wide-as-it-looks
  (is (= [5 4 2 2 1 2 0] (map terminal/width ["hello" "안녕" "한" "👩‍💻" "e\u0301" "❤️" "\u200b"])))
  (testing "macOS stores file names with separate letters"
    (is (= 4 (terminal/width (java.text.Normalizer/normalize "안녕" java.text.Normalizer$Form/NFD)))))
  (is (= ["하나 둘 " "  셋 넷 " "  다섯"] (map plain (terminal/wrap [[nil "하나 둘 셋 "] [:bold "넷 다섯"]] 8 2))))
  (is (= ["가나다" "라마"] (map plain (terminal/wrap [[nil "가나다라마"]] 7 0))))
  (is (= [""] (map plain (terminal/wrap [] 7 0))))
  (is (= ["가나…" "가나다"] (map plain [(terminal/cut [[nil "가나다라"]] 6) (terminal/cut [[nil "가나다"]] 6)]))))

(deftest keys-arrive-in-pieces
  (is (= [[[:text "a한"] [:enter] [:up] [:word-left] [:newline]] ""] (terminal/keys-in "a한\r\u001b[A\u001b[1;5D\u001b\r" false)))
  (testing "a lone escape is known only after a pause"
    (is (= [[] "\u001b"] (terminal/keys-in "\u001b" false)))
    (is (= [[[:escape]] ""] (terminal/keys-in "\u001b" true)))
    (is (= [[] "\u001b[1;"] (terminal/keys-in "\u001b[1;" false))))
  (testing "pasted text is not a series of commands"
    (is (= [[] "\u001b[200~one\r"] (terminal/keys-in "\u001b[200~one\r" true)))
    (is (= [[[:text "one\ntwo\u0003"] [:enter]] ""] (terminal/keys-in "\u001b[200~one\r\ntwo\u0003\u001b[201~\r" false))))
  (is (= [[] ""] (terminal/keys-in "\u001b[99;99z" false)))
  (let [bytes (.getBytes "한글" "UTF-8"), [text left] (terminal/decode (java.util.Arrays/copyOf bytes 4))]
    (is (= "한" text))
    (is (= "글" (first (terminal/decode (byte-array (concat left (drop 4 bytes)))))))))

(defn- markdown [cols & lines]
  (let [[state shown] (reduce (fn [[state shown] line] (let [[state more] (markdown/step state line)] [state (into shown more)])) [{:cols cols} []] lines)]
    (map (comp plain :spans) (into shown (second (markdown/finish state))))))

(deftest answers-are-shown-as-text
  (is (= ["제목" "• 하나 둘" "1. a_b * c" "문서 (https://x.y)" "  **raw** | `x`"]
         (markdown 80 "## 제목" "- **하나** *둘*" "1. a_b * c" "[문서](https://x.y)" "```clj" "**raw** | `x`" "```")))
  (let [table ["| 이름 | n |" "|:--|--:|" "| `가` | 10 |" "끝"]]
    (is (= ["이름  n" "────  ──" "가    10" "끝"] (map str/trimr (apply markdown 80 table))))
    (is (= ["• 이름: 가" "  n: 10" "끝"] (apply markdown 5 table)))))

(defn- press [state & keys] (reduce (fn [state key] (tui/on-key state (if (string? key) [:text key] [key]) 10000)) state keys))

(deftest editing
  (let [text (fn [& keys] (:text (apply press tui/initial keys)))]
    (is (= "한" (text "한글" :backspace)))
    (is (= "a" (text "a👩‍💻" :backspace)))
    (is (= "하나 " (text "하나 둘셋" :kill-word)))
    (is (= "xab" (text "ab" :home "x")))
    (is (= "a\nb" (text "a\\" :enter "b") (text "a" :newline "b")))
    (is (= "하!나\n둘셋" (text "하나\n둘셋" :left :up "!")))
    (is (= "no" (text "no\u001b\u0007"))))
  (let [sent (press tui/initial "one" :enter "two" :enter)]
    (is (= ["one" "two"] (:queued sent)))
    (is (= ["two" "one" "dra"] (map :text [(press sent "dra" :up) (press sent "dra" :up :up :up) (press sent "dra" :up :up :down :down)])))))

(deftest commands-are-offered
  (let [state (assoc tui/initial :commands [{:command "/new"} {:command "/resume" :hint "[ID]"} {:command "/review" :hint "PATH"} {:command "/helper" :kind :agent}])]
    (is (= ["/resume"] (:queued (press state "/re" :enter))))
    (is (= [[] "/review "] ((juxt :queued :text) (press state "/re" :down :enter))))
    (is (= "/helper " (:text (press state "/h" :tab)) (:text (press state "/h" :enter))))
    (is (= ["/unknown"] (:queued (press state "/unknown" :enter))))
    (is (= ["/re"] (:queued (press state "/re" :escape :enter))))))

(deftest stopping-and-leaving
  (let [busy (assoc tui/initial :busy {:label "Working" :since 0 :stoppable? true})]
    (testing "messages that waited come back"
      (is (= [[[:interrupt]] [] "next\ndraft"] ((juxt :effects :queued :text) (press busy "next" :enter "draft" :escape)))))
    (is (= [[:interrupt] [:leave]] (:effects (press busy "/exit" :enter)) (:effects (press busy :eof)))))
  (is (= [] (:effects (press tui/initial :interrupt)) (:effects (press tui/initial "x" :interrupt :interrupt))))
  (is (= [[:leave]] (:effects (press tui/initial :interrupt :interrupt)))))

(deftest the-screen-never-overflows
  (doseq [cols [12 40 100], rows [6 12 30]
          state [(press tui/initial (str/join "\n" (range 50)))
                 (assoc tui/initial :live (str/join " " (repeat 200 "긴 문장")) :busy {:label "Working" :since 0} :queued ["다음"])
                 (assoc tui/initial :dialog {:title (str/join " " (repeat 50 "질문")) :selected 5 :chosen #{} :options (repeat 6 {:label "선택" :description "설명 설명 설명"})})]]
    (let [{:keys [lines row col]} (tui/view (assoc state :cols cols :rows rows) 0)]
      (is (< (count lines) rows))
      (is (every? #(<= (terminal/width (plain %)) cols) lines))
      (is (or (nil? row) (and (< -1 row (count lines)) (< col cols)))))))

;; The whole interface

(defn- with-terminal
  "Run f with the interface. drive gets a function that waits for texts on the screen and then types."
  [drive f]
  (let [input (LinkedBlockingQueue.), output (StringBuffer.), calls (atom []), from (atom 0)
        terminal {:read! #(.poll input 20 TimeUnit/MILLISECONDS) :write! #(.append output ^String %) :size (constantly [70 24])
                  :raw! #(swap! calls conj :raw) :restore! #(swap! calls conj :restore)}
        shown #(str/replace (subs (str output) @from) #"\u001b\[[0-9;?]*[A-Za-z]" "")
        type! (fn [text typed & [question?]]
                (let [end (+ (System/currentTimeMillis) 8000)]
                  (while (and (not (str/includes? (shown) text)) (< (System/currentTimeMillis) end)) (Thread/sleep 10))
                  (is (str/includes? (shown) text))
                  ;; Answers typed at once are not meant for a question that just appeared.
                  (when question? (Thread/sleep 550))
                  (reset! from (.length output))
                  (.put input (.getBytes ^String typed "UTF-8"))))
        done (future (tui/run-on terminal f))]
    (drive type!)
    (is (= 0 (deref done 8000 :hangs)))
    {:output (str output) :calls @calls}))

(defn- talk [overrides drive]
  (with-terminal drive (fn [ui] (chat/run! (apply s/ctx :approve (:approve ui) (mapcat identity overrides)) {:provider "claude" :workspace (str (s/workspace)) :ui ui}))))

(deftest a-conversation
  (let [requests (atom [])
        {:keys [output calls]} (talk {:complete (s/scripted requests (s/calls "shell" {"command" "printf 'a\\033[31mred'"}) (s/final "**끝**났습니다"))}
                                     (fn [type!]
                                       (type! "Type a message" "안녕\r")
                                       (type! "Allow shell" "\r" true)
                                       (type! "끝났습니다" "\u0004")))]
    (is (= [:raw :restore] calls))
    (is (str/includes? output "Allowed"))
    (is (str/includes? output "a�[31mred"))
    (is (not (str/includes? output "a\u001b[31mred")))
    (is (str/includes? output "syzygy --resume s_"))
    (is (str/ends-with? output "\u001b[?2004l\u001b[?25h"))))

(deftest denying-with-a-reason-and-stopping
  (let [requests (atom [])]
    (talk {:complete (s/scripted requests (s/calls "write_file" {"path" "a" "content" "x"}) (s/calls "write_file" {"path" "b" "content" "x"}))}
          (fn [type!]
            (type! "Type a message" "go\r")
            (type! "Allow write_file" "use another folder\r" true)
            (type! "Allow write_file" "\u001b" true)
            (type! "Stopped." "\u0004")))
    (is (= 2 (count @requests)))
    (is (str/includes? (str (:blocks (second @requests))) "Reason: use another folder"))
    (is (empty? (.list (s/workspace))))))

(deftest answering-questions
  (let [requests (atom [])]
    (talk {:tools (tool/registry runtime/built-in-tools)
           :complete (s/scripted requests (s/calls "ask_user" {"questions" [{"question" "Which?" "options" [{"label" "A"} {"label" "B"} {"label" "C"}] "multiple" true}
                                                                            {"question" "Name?"} {"question" "Sure?" "options" [{"label" "Y"} {"label" "N"}]}]}))}
          (fn [type!]
            (type! "Type a message" "go\r")
            (type! "Which?" " \u001b[B\u001b[B \r" true)
            (type! "Name?" "태은\r" true)
            (type! "Sure?" "\u001b[A\r" true)
            (type! "exhausted" "\u0004")))
    (is (re-find #"(?s)Answer: A; C.*Answer: 태은.*The user skipped this" (str (:blocks (second @requests)))))))

(deftest the-status-shows-what-was-chosen
  (with-redefs [model/offers (constantly {:models [{:name "big"}] :levels ["low" "high"]})]
    (talk {} (fn [type!]
               (type! "Type a message" "/model\r")
               (type! "Which model?" "\u001b[B\r" true)
               (type! "Claude Code · big · " "/effort high\r")
               (type! "big · high effort · " "/mode\r")
               (type! "Which mode?" "\u001b[B\r" true)
               (type! "high effort · read-only mode" "\u0004")))))

(deftest stopping-a-turn
  (let [stopped (promise)]
    (talk {:complete (fn [{:keys [cancel on-delta]}]
                       (on-delta "working on it\n")
                       (cancel/on-cancel! cancel #(deliver stopped true))
                       (deref stopped 5000 nil)
                       {:type :error :error :cancelled})}
          (fn [type!]
            (type! "Type a message" "go\r")
            (type! "working on it" "\u001b")
            (type! "Stopped." "\u0003\u0003")))
    (is (= true (deref stopped 0 nil)))))

(deftest a-failure-does-not-lock-the-user-in
  (with-redefs [tui/on-key (fn [& _] (throw (IllegalStateException. "bug")))]
    (with-terminal (fn [type!] (type! "Type a message" "x"))
      (fn [ui] (try (chat/run! (s/ctx) {:provider "claude" :workspace (str (s/workspace)) :ui ui})
                    (catch clojure.lang.ExceptionInfo e (is (str/includes? (ex-message e) "--plain")) 0))))))

(deftest another-program-gets-the-terminal
  (let [{:keys [calls]} (with-terminal (fn [type!] (type! "Go on?" "y" true) (type! "after" ""))
                          (fn [{:keys [yes? hand-over]}]
                            (is (true? (yes? "Go on?")))
                            (hand-over #(println "not on the screen yet"))
                            (println "after")
                            (Thread/sleep 100)
                            0))]
    (is (= [:raw :restore :raw :restore] calls))))
