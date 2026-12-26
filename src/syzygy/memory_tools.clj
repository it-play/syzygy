(ns syzygy.memory-tools
  "Tools for memories and earlier conversations, and the periodic tidying of memories."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.memory :as memory]
            [syzygy.model :as model]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(def ^:private kind
  {"type" "string" "enum" ["preference" "project"]
   "description" "preference applies everywhere; project only in this repository"})

(def ^:private content (tool/string "One short statement of fact" :minLength 1 :maxLength memory/max-length))

(def ^:private replaces
  {"type" "array" "items" {"type" "string"} "description" "Ids of memories that this one makes unnecessary"})

(defn- assess-loss
  "What the user wrote may only go when the user agrees."
  [{:keys [db]} ids]
  (when-let [own (seq (filter #(= "user" (:author %)) (keep #(memory/fetch db %) ids)))]
    {:ask (str "replaces or removes a memory you wrote: " (str/join "; " (map :content own)))}))

(defn- source [{:keys [db session call-id]}]
  (merge {:workspace (:workspace session) :author "agent"}
         ;; The session that tidies is deleted, so it cannot be looked up later.
         (when (not= "tidy" (:kind session))
           {:session-id (:id session) :message-id (:message-id (store/tool-call db call-id))})))

(def ^:private saves-per-turn 3)

(def ^:private memory-save
  {:name "memory_save" :group :memory :risk :state
   :description "Save one lasting fact for later sessions, or a new version of one."
   :schema (tool/object "kind" kind "content" content "replaces?" replaces)
   :subject #(get % "content")
   :assess (fn [ctx {:strs [replaces]}] (assess-loss ctx replaces))
   :run (fn [{:keys [db config turn-id] :as ctx} {:strs [kind content replaces]}]
          (when (>= (:n (db/query-one db "SELECT count(*) AS n FROM tool_calls WHERE turn_id = ? AND name = 'memory_save' AND status = 'done'" turn-id))
                    saves-per-turn)
            (util/fail! (str "Not saved: at most " saves-per-turn " facts in one turn. Keep only the ones that matter most.")))
          (let [id (memory/save! db config (assoc (source ctx) :kind kind :content content :replaces replaces))
                {:keys [project]} (memory/fetch db id)
                {:keys [percent] :as usage} (first (filter #(= project (:project %)) (memory/usage config (memory/all db))))]
            (str "Saved as " id ". In use: " (memory/usage-text usage) "."
                 (when (> percent 80) " Merge or shorten entries with memory_tidy before you add more.")
                 (when-let [close (seq (memory/similar db id))]
                   (str "\nThese may say the same. If so, merge them with memory_tidy:\n" (str/join "\n" (map memory/line close)))))))})

(def ^:private memory-tidy
  {:name "memory_tidy" :group :memory :risk :state
   :description "Merge, shorten and remove saved memories in one step. Either everything is applied or nothing."
   :schema (tool/object "facts?" {"type" "array" "maxItems" 40 "description" "New wording, each with the ids it replaces"
                                  "items" (tool/object "kind" kind "content" content "replaces?" replaces)}
                        "remove?" {"type" "array" "items" {"type" "string"} "description" "Ids of memories that are wrong or no longer matter"})
   :subject (fn [{:strs [facts remove]}] (str (count facts) " new, removes " (str/join ", " (concat (mapcat #(get % "replaces") facts) remove))))
   :assess (fn [ctx {:strs [facts remove]}] (assess-loss ctx (concat (mapcat #(get % "replaces") facts) remove)))
   :run (fn [{:keys [db config session] :as ctx} {:strs [facts remove]}]
          (when (and (= "tidy" (:kind session)) (some #(empty? (get % "replaces")) facts))
            (util/fail! "Every fact must name the memories it replaces. Do not add new ones."))
          (let [facts (mapv #(update-keys % keyword) facts)]
            (memory/change! db config (assoc (source ctx) :facts facts :remove remove))
            (str "Done. In use: " (or (not-empty (str/join ", " (map memory/usage-text (memory/usage config (memory/snapshot db config (:workspace session))))))
                                      "nothing"))))})

(def ^:private memory-search
  {:name "memory_search" :group :memory :risk :read :parallel? true
   :description "Search saved memories by words. Shows where each one came from."
   :schema (tool/object "query" (tool/string "Words to look for" :minLength 1))
   :run (fn [{:keys [db session]} {:strs [query]}]
          (if-let [found (seq (memory/search db (:workspace session) query 20))]
            (str/join "\n" (map memory/line found))
            "No matching memories"))})

(def ^:private memory-forget
  {:name "memory_forget" :group :memory :risk :admin
   :description "Delete a saved memory for good, when the user asks for it."
   :schema (tool/object "id" (tool/string "Memory id such as m_1a2b3c"))
   :subject #(get % "id")
   :assess (fn [{:keys [db]} {:strs [id]}]
             (when-let [{:keys [content]} (memory/fetch db id)] {:ask (str "deletes the memory: " content)}))
   :run (fn [{:keys [db]} {:strs [id]}] (memory/delete! db id) (str "Deleted " id))})

(def ^:private session-search
  {:name "session_search" :group :memory :risk :read :parallel? true
   :description "Search what the user and you said in earlier conversations."
   :schema (tool/object "query" (tool/string "Words to look for" :minLength 1))
   :run (fn [{:keys [db session]} {:strs [query]}]
          (or (seq (memory/search-sessions db {:exclude (:id session)} query)) "No matches"))})

(def all [memory-save memory-tidy memory-search memory-forget session-search])

;; Tidying

(def ^:private tidy-request
  "Tidy the saved memories below. They are read in every session, so fewer and shorter is better, but nothing useful may be lost.
- Merge entries that say the same or belong together. Keep every detail that still matters.
- When two contradict each other, keep the newer one.
- Remove what was only true for a while, what a look at the files would show, and what would not change how you work.
- Shorten what is wordy. Do not add anything that is not there, and do not weaken a clear statement.
- Leave entries marked as written by the user alone.
Apply all changes in one call of memory_tidy, then finish with one sentence. If they are fine as they are, do not call it and say so.")

(defn- tidy-scope!
  "Let the model tidy one scope. The session serves no other purpose and is deleted afterwards."
  [{:keys [db config] :as ctx} provider {:keys [project]}]
  (let [workspace (or project (str (home/dir "empty")))
        memories (filter #(= project (:project %)) (memory/all db))
        before (transduce (map (comp count :content)) + memories)
        id (store/create-session! db {:kind "tidy" :title "Tidy memories" :provider provider :workspace workspace})
        entry (fn [{:keys [id content author updated-at]}]
                (str "- " id " (" (.toLocalDate (.atZone (java.time.Instant/ofEpochMilli updated-at) (java.time.ZoneId/systemDefault)))
                     (when (= author "user") ", written by the user") "): " content))]
    (try
      (let [{:keys [status error]} (agent/run-turn! (-> ctx (update :tools select-keys ["memory_tidy"])
                                                        (assoc :approve (constantly {:decision :unattended}) :on-event nil)
                                                        (assoc-in [:config :limits :max-steps] 4))
                                                    id (str tidy-request "\n\nKind: " (if project "project" "preference") "\n"
                                                            (str/join "\n" (map entry memories))))
            now (filter #(= project (:project %)) (memory/all db))]
        (when-not (= status :done) (util/fail! (or error "Cancelled")))
        {:project project :entries [(count memories) (count now)] :before before
         :after (transduce (map (comp count :content)) + now)})
      (finally (store/delete-session! db id)))))

(defn- worth-tidying? [memories {:keys [percent]} since]
  (and (some #(= "agent" (:author %)) memories)
       (>= (count memories) 4)
       (or (>= percent 80) (>= (count (filter #(> (:updated-at %) since) memories)) 5))))

(defn- tidying-provider [{:keys [db config]}]
  (first (filter #(and % (model/tools? %))
                 (cons (:provider config)
                       (map :provider (db/query db "SELECT provider FROM sessions WHERE kind = 'chat' ORDER BY updated_at DESC LIMIT 10"))))))

(defn tidy!
  "Tidy the scopes that need it, or with :force all of them. Every scope is looked at once in
  :tidy-days. Returns what changed."
  [{:keys [db config] :as ctx} & {:keys [force provider]}]
  (let [{:keys [tidy tidy-days]} (:memory config)
        provider (or provider (tidying-provider ctx))
        interval (* tidy-days 24 60 60 1000)
        all (group-by :project (memory/all db))]
    ;; Left behind by a process that was killed.
    (db/exec! db "DELETE FROM sessions WHERE kind = 'tidy' AND NOT EXISTS (
                    SELECT 1 FROM turns t WHERE t.session_id = sessions.id AND t.status = 'running')")
    (when (and provider (or force (and tidy (not= :read-only (:mode config)))))
      (vec (for [{:keys [project] :as usage} (memory/usage config (memory/all db))
                 :let [task (str "tidy:" (or project "preference"))
                       last-run (or (:started-at (db/query-one db "SELECT started_at FROM maintenance WHERE task = ?" task)) 0)]
                 :when (and (or (nil? project) (.isDirectory (java.io.File. ^String project)))
                            (or force (worth-tidying? (all project) usage last-run))
                            ;; The first memories of a scope get some days to settle, too.
                            (or force (store/claim-task! db task interval)))]
             (try
               (let [result (tidy-scope! ctx provider usage)]
                 (store/finish-task! db task nil)
                 result)
               (catch Exception e
                 (store/postpone-task! db task interval)
                 (throw e))))))))

(defn tidy-text [{:keys [project entries before after]}]
  (str (if project (str "Project " project) "Preferences") ": " (first entries) " memories with " before " characters, now "
       (second entries) " with " after))
