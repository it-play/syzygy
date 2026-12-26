(ns syzygy.question
  "Lets the agent ask the user something. The answer becomes the result of the call. When nobody is
  there, a scheduled or remote session waits for it just as it waits for an approval."
  (:require [clojure.string :as str]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(def tool
  {:name "ask_user" :group :user :risk :read :question? true
   :description "Ask the user up to four questions and wait for the answers. The user can always answer in their own words or skip, so do not add options such as Other."
   :schema {"type" "object" "required" ["questions"] "additionalProperties" false
            "properties"
            {"questions"
             {"type" "array" "minItems" 1 "maxItems" 4
              "items" (tool/object
                       "question" (tool/string "One specific question" :minLength 1 :maxLength 500)
                       "options?" {"type" "array" "minItems" 2 "maxItems" 6
                                   "description" "Choices, the one you recommend first. Leave out for an open question."
                                   "items" (tool/object "label" (tool/string "A few words" :minLength 1 :maxLength 100)
                                                        "description?" (tool/string "What choosing it means" :maxLength 300))}
                       "multiple?" {"type" "boolean" "description" "More than one option can be chosen"})}}}
   :subject #(str/join " / " (map (fn [q] (get q "question")) (get % "questions")))
   ;; The agent loop asks. It never runs this tool.
   :run (fn [_ _] (util/fail! "Questions cannot be asked here"))})

(def nobody
  "Nobody is available to answer. Continue with the safest sensible choice and say in your answer what you assumed. If a wrong guess would do damage, stop and explain what you need to know.")

(defn parse-answer
  "Read what the user typed: numbers of options, own words or nothing."
  [{:strs [options multiple]} text]
  (let [text (str/trim (or text ""))
        numbers (when (re-matches #"\d{1,2}(?:[\s,]+\d{1,2})*" text) (mapv parse-long (re-seq #"\d+" text)))
        chosen (when (and (seq options) (seq numbers) (every? #(<= 1 % (count options)) numbers))
                 (mapv #(get (nth options (dec %)) "label") (distinct numbers)))]
    (cond
      (str/blank? text) {"status" "skipped"}
      (and (next chosen) (not multiple)) (util/fail! "Choose only one option")
      chosen {"status" "answered" "chosen" chosen}
      (and (seq options) (seq numbers)) (util/fail! (str "Choose a number from 1 to " (count options)))
      :else {"status" "answered" "text" text})))

(defn result
  "What the model reads. answers belong to the questions in the same order."
  [questions answers]
  (str/join "\n" (for [[{:strs [question]} {:strs [status chosen text]}] (map vector questions answers)]
                   (str "- " question "\n  "
                        (if (= status "answered")
                          (str "Answer: " (str/join "; " (cond-> (vec chosen) text (conj text))))
                          "The user skipped this. Use your judgement.")))))

(defn check-answers!
  "Answers from a client: a list of {status, chosen, text} in the order of the questions."
  [questions answers]
  (when-not (and (sequential? answers) (= (count questions) (count answers)) (every? map? answers))
    (util/fail! (str "Give one answer for each of the " (count questions) " questions")))
  (doseq [[{:strs [options multiple]} {:strs [status chosen text]}] (map vector questions answers)]
    (when-not (or (= status "skipped")
                  (and (= status "answered") (or (seq chosen) (and (string? text) (not (str/blank? text))))
                       (every? (set (map #(get % "label") options)) chosen)
                       (or multiple (<= (count chosen) 1))))
      (util/fail! "An answer needs status skipped, or status answered with text or offered options in chosen")))
  answers)

(defn ask-in-terminal
  "Show the questions one by one. read-answer shows a prompt and returns a line, or nil at the end
  of the input. Returns the answers, or nil when the user leaves."
  [questions say read-answer]
  (loop [[{:strs [question options multiple] :as current} & more] questions, answers []]
    (if-not current
      answers
      (do
        (say "\n? " question)
        (doseq [[i {:strs [label description]}] (map-indexed vector options)]
          (say "  " (inc i) ") " label (when description (str " - " description))))
        (let [line (read-answer (cond multiple "Numbers separated by commas, your own words, or enter to skip: "
                                      (seq options) "A number, your own words, or enter to skip: "
                                      :else "Your answer, or enter to skip: "))
              answer (when line (try (parse-answer current line) (catch clojure.lang.ExceptionInfo e (say (ex-message e)) :again)))]
          (cond (nil? line) nil
                (= answer :again) (recur (cons current more) answers)
                :else (recur more (conj answers answer))))))))
