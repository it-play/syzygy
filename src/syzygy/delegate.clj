(ns syzygy.delegate
  "Subagents. Each task gets its own session and returns only its final answer. A subagent starts
  without the parent's conversation, has fewer tools and is cancelled together with the parent."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.store :as store]
            [syzygy.tool :as tool])
  (:import [java.util.concurrent Semaphore]))

;; Lasting changes stay with the agent that talks to the user.
(def ^:private parent-only #{"memory_save" "memory_forget" "skill_propose" "schedule_create" "schedule_cancel"})

(defn- child-tools [{:keys [tools config]} depth]
  (cond-> (apply dissoc tools parent-only)
    (>= depth (get-in config [:limits :max-depth])) (dissoc "delegate")))

(defn- run-task! [{:keys [db session on-event] :as ctx} {:strs [goal context]}]
  (let [depth (inc (:depth session))
        id (store/create-session! db {:kind "subagent" :title goal :provider (:provider session)
                                      :workspace (:workspace session) :parent-id (:id session) :depth depth})]
    (when (= 1 (:tainted (store/session db (:id session)))) (store/taint! db id))
    (when on-event (on-event {:type "subagent.started" :session-id id :data {:goal goal}}))
    (assoc (agent/run-turn!
            (assoc (agent/without-deferral ctx) :tools (child-tools ctx depth))
            id (if (str/blank? context) goal (str context "\n\nTask: " goal)))
           :session-id id)))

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
              (map-indexed (fn [i {:keys [status text error session-id]}]
                             (str "## Task " (inc i) ": " (name status) (when session-id (str " (" session-id ")"))
                                  "\n" (or text error "No answer")))
                           results))))

(def tool
  ;; Delegating is harmless by itself. The calls of a subagent go through the policy.
  {:name "delegate" :risk :read :untrusted? true :timeout-ms (* 60 60 1000)
   :description "Give independent tasks to subagents that work at the same time. They know nothing about this conversation, so include every path, fact and constraint they need. Use it for work that splits into parts, not for one small step."
   :schema {"type" "object" "required" ["tasks"] "additionalProperties" false
            "properties" {"tasks" {"type" "array" "minItems" 1 "maxItems" 8
                                   "items" (tool/object "goal" (tool/string "What to achieve and what to report" :minLength 1)
                                                        "context?" (tool/string "Background the subagent needs"))}}}
   :subject #(str/join "; " (map (fn [t] (get t "goal")) (get % "tasks")))
   :run (fn [ctx {:strs [tasks]}] (run-tasks! ctx tasks))})
