(ns syzygy.delegate
  "Subagents. Each task gets its own session and returns only its final answer. A subagent starts
  without the parent's conversation, has fewer tools and is cancelled together with the parent. A
  named agent adds instructions and narrows the tools; it can never widen them."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.discover :as discover]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util]
            [syzygy.worktree :as worktree])
  (:import [java.util.concurrent Semaphore]))

;; Lasting changes and questions stay with the agent that talks to the user.
(def ^:private parent-only
  #{"memory_save" "memory_tidy" "memory_forget" "skill_propose" "schedule_create" "schedule_cancel" "ask_user"})

(def ^:private other-names
  "What agent definitions written for other clients call our tools."
  {"read" ["read_file"] "grep" ["search_files"] "glob" ["list_files"] "ls" ["list_files"]
   "edit" ["edit_file"] "multiedit" ["edit_file"] "write" ["write_file"] "bash" ["shell"]
   "webfetch" ["web_fetch"] "websearch" ["web_search"] "skill" ["skill_view" "skill_run"]
   "agent" ["delegate"] "task" ["delegate"]})

(defn- named-tools
  "The tools that a list in an agent definition refers to."
  [tools entries]
  (set (for [entry entries
             :let [id (str/replace entry #"\(.*\)$" "")]
             pattern (get other-names (str/lower-case id) [id])
             found (keys tools) :when (util/glob-match? pattern found)]
         found)))

(defn- child-tools [{:keys [tools config]} depth definition]
  (let [available (cond-> (apply dissoc tools parent-only)
                    (>= depth (get-in config [:limits :max-depth])) (dissoc "delegate"))
        wanted (seq (:tools definition))
        chosen (cond-> available
                 wanted (select-keys (named-tools available wanted))
                 true (#(apply dissoc % (named-tools available (:without definition)))))]
    (when (and wanted (empty? chosen))
      (util/fail! (str "The agent " (:name definition) " asks for tools that do not exist here: " (str/join ", " wanted))))
    chosen))

(defn- model-for
  "A definition can name a model of another provider. Then the subagent uses the usual one."
  [provider wanted]
  (when (and wanted (re-find (case provider "claude" #"^(sonnet|opus|haiku|fable|claude-.+)$" "codex" #"^(gpt-.+|o\d.*)$" #"(?!)") wanted))
    wanted))

(defn- definition-of [ctx {:keys [workspace]} id]
  (when-not (str/blank? id)
    (let [{:keys [agents]} (discover/catalog ctx workspace)]
      (or (get agents (str/lower-case id))
          (util/fail! (str "No agent named " id ". " (if (seq agents) (str "Available: " (str/join ", " (keys agents))) "None are defined.")))))))

(defn- run-task! [{:keys [db session on-event config] :as ctx} {:strs [goal context worktree agent]}]
  (let [depth (inc (:depth session))
        {:keys [max-steps read-only?] :as definition} (definition-of ctx session agent)
        tools (child-tools ctx depth definition)
        id (store/create-session! db {:kind "subagent" :title goal :provider (:provider session)
                                      :workspace (:workspace session) :parent-id (:id session) :depth depth
                                      :agent (:name definition) :model (or (model-for (:provider session) (:model definition)) (:model session))})]
    (when (or (= :project (:origin definition)) (= 1 (:tainted (store/session db (:id session))))) (store/taint! db id))
    ;; Without permission to change files a copy of them has no use.
    (when (and (or worktree (:worktree? definition)) (not read-only?) (not= :read-only (:mode config)))
      (worktree/create! db id (:workspace session)))
    (when on-event (on-event {:type "subagent.started" :session-id id :data {:goal goal :agent (:name definition)}}))
    (let [ctx (cond-> (assoc (agent/without-deferral ctx) :tools tools :role definition)
                read-only? (assoc-in [:config :mode] :read-only)
                (and max-steps (pos? max-steps)) (assoc-in [:config :limits :max-steps] (min max-steps (get-in config [:limits :max-steps]))))
          result (agent/run-turn! ctx id (if (str/blank? context) goal (str context "\n\nTask: " goal)))]
      (assoc result :session-id id :agent (:name definition) :changes (worktree/finish! db id)))))

(defn- run-tasks! [{:keys [config cancel] :as ctx} tasks]
  (let [slots (Semaphore. (max 1 (get-in config [:limits :max-children])))
        run (fn [task]
              (.acquire slots)
              (try
                (if (cancel/cancelled? cancel) {:status :cancelled} (run-task! ctx task))
                (catch Exception e {:status :error :error (ex-message e)})
                (finally (.release slots))))
        results (mapv deref (mapv #(future (run %)) tasks))]
    (str/join "\n\n"
              (map-indexed (fn [i {:keys [status text error session-id agent changes]}]
                             (str "## Task " (inc i) (when agent (str " by " agent)) ": " (name status)
                                  (when session-id (str " (" session-id ")"))
                                  "\n" (or text error "No answer")
                                  (when changes (str "\n\n" changes))))
                           results))))

(def tool
  ;; Delegating is harmless by itself. The calls of a subagent go through the policy.
  {:name "delegate" :group :agents :risk :read :untrusted? true :timeout-ms (* 60 60 1000)
   :description "Give independent tasks to subagents that work at the same time. They know nothing about this conversation, so include every path, fact and constraint they need. Use it for work that splits into parts or that fits one of the listed agents, not for one small step."
   :schema {"type" "object" "required" ["tasks"] "additionalProperties" false
            "properties" {"tasks" {"type" "array" "minItems" 1 "maxItems" 8
                                   "items" (tool/object "goal" (tool/string "What to achieve and what to report" :minLength 1)
                                                        "context?" (tool/string "Background the subagent needs")
                                                        "agent?" (tool/string "Name of a listed agent")
                                                        "worktree?" {"type" "boolean" "description" "Work in a separate checkout of the last commit"})}}}
   :subject #(str/join "; " (map (fn [t] (str (when (get t "agent") (str (get t "agent") ": ")) (get t "goal"))) (get % "tasks")))
   :run (fn [ctx {:strs [tasks]}] (run-tasks! ctx tasks))})
