(ns syzygy.skill-tools
  "Tools that let the model load, run and propose skills."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.script :as script]
            [syzygy.skill :as skill]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(def ^:private skill-name (tool/string "Skill name"))

(def ^:private skill-view
  {:name "skill_view" :risk :read :parallel? true
   :description "Load the instructions of a skill, or one of its scripts."
   :schema (tool/object "name" skill-name "script?" (tool/string "Script file name"))
   :subject #(get % "name")
   :run (fn [{:keys [db session]} {:strs [name script]}]
          (let [{:keys [body files version tools] :as found} (skill/active db name)
                scripts (keep #(second (re-matches #"scripts/(.*)" %)) (keys files))]
            (if script
              (or (get files (str "scripts/" script)) (util/fail! (str "No script " script " in " name)))
              (do (skill/record-use! db found (:id session) "view" nil)
                  (str "# " name " v" version "\n\n" body
                       (when (seq scripts)
                         (str "\n\nScripts (run with skill_run): " (str/join ", " scripts)
                              "\nTools they may call: " (if (seq tools) (str/join ", " tools) "none"))))))))})

(def ^:private skill-run
  ;; The user reviewed the script, and every tool it calls still goes through the policy.
  {:name "skill_run" :risk :read :untrusted? true :timeout-ms (* 30 60 1000)
   :description "Run a script that belongs to a skill. Returns its value and printed output."
   :schema (tool/object "name" skill-name
                        "script" (tool/string "Script file name")
                        "input?" {"type" "object" "description" "Available to the script as input"})
   :subject #(str (get % "name") "/" (get % "script"))
   :run (fn [{:keys [db session cancel] :as ctx} {:strs [name script input]}]
          (let [{:keys [files tools] :as found} (skill/active db name)
                code (or (get files (str "scripts/" script)) (util/fail! (str "No script " script " in " name)))
                call (fn [tool-name args]
                       (cond
                         (not (contains? tools tool-name))
                         {:status "denied" :result (str "the skill does not list the tool " tool-name)}
                         (str/starts-with? tool-name "skill_")
                         {:status "denied" :result "a script cannot use skill tools"}
                         :else (agent/call-tool! ctx tool-name args)))]
            (try
              (let [result (script/run-script! {:code code :input (or input {}) :call-tool call :cancel cancel})]
                (skill/record-use! db found (:id session) script "ok")
                result)
              (catch Exception e
                (skill/record-use! db found (:id session) script (str "failed: " (ex-message e)))
                (throw e)))))})

(def ^:private skill-propose
  {:name "skill_propose" :risk :state
   :description "Submit a draft of a new skill, or of a new version of an existing one. The user reviews it before it can be used. Write general instructions, not a log of what happened."
   :schema (tool/object
            "name" (tool/string "Lowercase letters, digits and hyphens")
            "description" (tool/string "When to use the skill, in one sentence" :maxLength 300)
            "instructions" (tool/string "Markdown: when to use it, steps, pitfalls and how to verify the result")
            "tools?" {"type" "array" "items" {"type" "string"}
                      "description" "Names of the tools that the scripts call"}
            "scripts?" {"type" "array"
                        "items" (tool/object "file" (tool/string "File name such as summarize.clj")
                                             "code" (tool/string "Clojure without Java interop. (tool/call \"name\" {\"arg\" 1}) runs a tool and returns its text; input holds the input map; json/read-str and json/write-str are available. The last value is the result."))}
            "note" (tool/string "What this version is for or changes"))
   :subject #(get % "name")
   :run (fn [{:keys [db session]} {:strs [note] :as args}]
          (let [{:keys [name version]} (skill/draft! db (skill/render args)
                                                     {:author "agent" :note note :session-id (:id session)})]
            (str "Saved draft " name " v" version ". It is inactive until the user runs: syzygy skill approve "
                 name " " version)))})

(def all [skill-view skill-run skill-propose])
