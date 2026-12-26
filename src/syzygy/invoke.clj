(ns syzygy.invoke
  "Messages that start with /name. A skill adds its instructions to the message. An agent gets the
  rest of the message as its task, in a subagent of its own. /skill:name and /agent:name choose
  between two that share a name."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.discover :as discover]
            [syzygy.model :as model]
            [syzygy.store :as store]
            [syzygy.util :as util]))

(defn command
  "Returns [kind name rest] for text such as /review src, or nil for ordinary text and paths."
  [text]
  (when-let [[_ kind id arguments] (re-matches #"(?s)/(?:(skill|agent):)?([\p{L}\p{N}][\p{L}\p{N}_-]*)(?:\s+(.*))?" (str/trim text))]
    [(some-> kind keyword) (str/lower-case id) (or arguments "")]))

(defn commands
  "What can be called with a slash."
  [ctx workspace]
  (let [{:keys [skills agents]} (discover/catalog ctx workspace)]
    (for [{:keys [kind name description hint user? origin]} (concat (vals skills) (vals agents)) :when user?]
      {:kind kind :origin origin :description description :hint hint
       :command (str "/" (when (and (= kind :agent) (contains? skills name)) "agent:") name)})))

(defn prepare
  "Returns the additions to a turn that runs a command, or nil when the text names none."
  [ctx {:keys [workspace provider]} text]
  (when-let [[kind id arguments] (command text)]
    (let [{:keys [skills agents]} (discover/catalog ctx workspace)
          found-skill (when-not (= kind :agent) (get skills id))
          found-agent (when-not (= kind :skill) (get agents id))]
      (cond
        (:user? found-skill)
        {:meta {:skill {:name id :text (str/replace (discover/skill-text found-skill) "$ARGUMENTS" arguments)}}
         :taint? (= :project (:origin found-skill))}

        found-agent
        (do
          (when-not (model/tools? provider) (util/fail! (str provider " cannot use agents. Choose claude or codex.")))
          (when (str/blank? arguments) (util/fail! (str "Give the agent a task: /" id " TASK")))
          {:calls [{:name "delegate" :args {"tasks" [{"agent" id "goal" arguments}]}}]})))))

(defn run!
  "Like agent/run-turn!, but understands commands."
  [{:keys [db] :as ctx} session-id text]
  (agent/run-turn! ctx session-id text (prepare ctx (store/session db session-id) text)))
