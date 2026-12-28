(ns syzygy.commands
  "The commands that need the database. syzygy.cli loads this namespace only when one is used."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.attach :as attach]
            [syzygy.chat :as chat]
            [syzygy.cleanup :as cleanup]
            [syzygy.connect :as connect]
            [syzygy.daemon :as daemon]
            [syzygy.db :as db]
            [syzygy.discover :as discover]
            [syzygy.home :as home]
            [syzygy.invoke :as invoke]
            [syzygy.memory :as memory]
            [syzygy.memory-tools :as memory-tools]
            [syzygy.policy :as policy]
            [syzygy.provider :as provider]
            [syzygy.question :as question]
            [syzygy.render :as render]
            [syzygy.runtime :as runtime]
            [syzygy.schedule :as schedule]
            [syzygy.server :as server]
            [syzygy.skill :as skill]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.tui :as tui]
            [syzygy.util :as util]
            [syzygy.verify :as verify]
            [syzygy.worktree :as worktree]))

(defn- parse-options
  "Separate --name value pairs and the given --flags from the other arguments. -- ends options."
  [args flags known]
  (loop [[arg & more] args, options {}, rest-args []]
    (cond
      (nil? arg) [options rest-args]
      (= arg "--") [options (into rest-args more)]
      (str/starts-with? arg "--")
      (let [k (keyword (subs arg 2))]
        (cond
          (contains? flags k) (recur more (assoc options k true) rest-args)
          (not (contains? known k)) (util/fail! (str "Unknown option " arg) {:exit 2})
          (empty? more) (util/fail! (str arg " needs a value") {:exit 2})
          :else (recur (next more) (assoc options k (first more)) rest-args)))
      :else (recur more options (conj rest-args arg)))))

(defn- number [text what]
  (or (some-> text parse-long) (util/fail! (str "Give " what " as a number") {:exit 2})))

(defn- usage! [text] (util/fail! (str "Usage: syzygy " text) {:exit 2}))

(defn- with-db [f]
  (let [db (db/open!)]
    (try (store/recover! db) (f db) (finally (db/close! db)))))

(defn- with-runtime [options f]
  (let [ctx (runtime/open! options)]
    (doseq [warning (:warnings ctx)] (render/say "Warning: " warning))
    (try (f ctx) (finally ((:close ctx))))))

(defn- print-lines [lines empty-text]
  (println (if (seq lines) (str/join "\n" lines) empty-text))
  0)

;; Conversations

(defn- provider-first
  "Take a leading provider name off the arguments."
  [args]
  (if (contains? provider/providers (first args)) [(first args) (rest args)] [nil args]))

(defn- chat [args]
  (let [[{:keys [resume worktree plain]} [provider & extra]] (parse-options args #{:worktree :plain} #{:resume})]
    (when (or extra (and resume worktree)) (usage! "[provider] [--worktree | --resume ID] [--plain]"))
    ((if plain #(% chat/plain) tui/run)
     (fn [ui]
       ;; The first start leads through the setup and straight on to the conversation.
       (when (and (util/terminal?) (not (or provider resume (:provider (home/config))))) (connect/setup! nil ui))
       (with-runtime {:approve (:approve ui)}
         (fn [ctx]
           (chat/run! ctx {:provider (when-not (and resume (not provider)) (runtime/choose-provider (:config ctx) provider))
                           :workspace (home/workspace) :session-id resume :worktree worktree :ui ui})))))))

(defn- run [args]
  (let [[{:keys [session worktree]} args] (parse-options args #{:worktree} #{:session})
        [provider words] (provider-first args)
        prompt (if (= ["-"] words) (slurp *in*) (str/join " " words))]
    (when (or (str/blank? prompt) (and session worktree)) (usage! "run [provider] [--worktree | --session ID] <prompt>"))
    (with-runtime {:approve (if (and (util/terminal?) (not= ["-"] words)) (chat/approver) runtime/unattended)}
      (fn [{:keys [db config] :as ctx}]
        (let [id (if session
                   (:id (store/find-session db session))
                   (store/create-session! db {:provider (runtime/choose-provider config provider)
                                              :workspace (home/workspace)}))
              _ (when worktree (render/say "Working in " (worktree/create! db id (home/workspace))))
              result (chat/with-interrupt (assoc ctx :on-event (render/printer id)) #(invoke/run! % id prompt))]
          (render/say "Session " id)
          (when worktree (some-> (worktree/finish! db id) render/say))
          (cleanup/run-if-due! ctx)
          (if (= :done (:status result)) 0 1))))))

(defn- delete! [db id]
  (when-let [reason (cleanup/delete-session! db id)] (util/fail! (str "Not deleted: " reason)))
  (cleanup/compact-file! db)
  (print-lines ["Deleted"] nil))

(defn- session [[action id & extra]]
  (with-db
    (fn [db]
      (let [find #(store/find-session db (or id (usage! (str "session " action " ID"))))]
        (when extra (usage! "session list | show ID | cancel ID | delete ID | keep ID | unkeep ID"))
        (case action
          "list" (let [config (home/config)]
                   (print-lines (for [{:keys [id kind provider status title pinned] :as found}
                                      (store/sessions db {:kinds ["chat" "job" "review"] :limit 50})
                                      :let [left (cleanup/days-left config found)]]
                                  (format "%s  %-6s  %-8s  %-11s  %-13s  %s" id kind provider (or status "-")
                                          (cond (pos? pinned) "kept" left (str left " days left") :else "") (or title "")))
                                "No sessions"))
          ("keep" "unkeep") (do (db/exec! db "UPDATE sessions SET pinned = ? WHERE id = ?" (if (= action "keep") 1 0) (:id (find)))
                                (print-lines [(if (= action "keep") "It will not be deleted automatically" "It can be deleted automatically again")] nil))
          "show" (let [{:keys [id provider workspace]} (find)
                       calls (store/calls-by-message db id)]
                   (println (str id "  " provider "  " workspace))
                   (doseq [{:keys [role content] message-id :id} (store/messages db id)]
                     (println (str "\n[" role "] " content))
                     (doseq [{:keys [name args status result]} (get calls message-id)]
                       (println (str "  > " (render/call-line name args) "\n    " status ": " (util/one-line result 200)))))
                   0)
          "cancel" (if (agent/cancel-turn! {:db db} (:id (find)))
                     (print-lines ["Cancelling"] nil)
                     (util/fail! "The session is not running"))
          "delete" (delete! db (:id (find)))
          (usage! "session list | show ID | cancel ID | delete ID | keep ID | unkeep ID"))))))

(defn- worktrees [args]
  (let [[{:keys [force]} [action id & extra]] (parse-options args #{:force} #{})
        usage #(usage! "worktree list | remove ID [--force]")]
    (when extra (usage))
    (with-db
      (fn [db]
        (case action
          "list" (print-lines (for [{:keys [id path branch session-id] :as found} (worktree/all db)]
                                (str id "  " session-id "  " branch "\n  " path "\n  "
                                     (if-let [reason (worktree/unsaved found)] (str "has " reason) "nothing to lose")))
                              "No worktrees")
          "remove" (let [found (or (first (filter #(= id (:id %)) (worktree/all db))) (util/fail! (str "No worktree " id)))]
                     (when-let [reason (worktree/remove! db found :force force)]
                       (util/fail! (str "Not removed: it has " reason ". --force removes it anyway.")))
                     (print-lines ["Removed"] nil))
          (usage))))))

(defn- cleanup-command [[action value & extra]]
  (let [usage #(usage! "cleanup [preview | on | off | days N]")
        show (fn [] (let [{:keys [enabled days]} (:cleanup (home/config))]
                      (str "Automatic cleanup: " (if enabled (str "on, after " days " days without use") "off"))))
        report (fn [title {:keys [kept] :as result}]
                 (print-lines (cons (str title " " (cleanup/summary result)) (map #(str "Kept " %) kept)) nil))]
    (when (or extra (and value (not= action "days"))) (usage))
    (case action
      ("on" "off") (do (home/set-setting! :cleanup :enabled (= action "on")) (print-lines [(show)] nil))
      "days" (let [days (number value "the days")]
               (when-not (pos? days) (usage))
               (home/set-setting! :cleanup :days days)
               (print-lines [(show)] nil))
      "preview" (with-db #(do (println (show)) (report "Would delete:" (cleanup/run! {:db % :config (home/config)} :preview true))))
      nil (with-db #(do (println (show)) (report "Deleted:" (cleanup/run! {:db % :config (home/config)}))))
      (usage))))

;; Memory

(defn- memories [[action & args]]
  (let [[{:keys [kind]} args] (parse-options args #{} #{:kind})
        text (str/join " " args)
        config (home/config)]
    (if (= action "tidy")
      (with-runtime {}
        (fn [ctx]
          (print-lines (map memory-tools/tidy-text (memory-tools/tidy! ctx :force true :provider (runtime/choose-provider config (or (first args) (:provider config)))))
                       "No memories")))
      (with-db
        (fn [db]
          (case action
            "list" (let [memories (memory/all db), usage (into {} (map (juxt :project identity)) (memory/usage config memories))]
                     (print-lines (for [[project found] (sort-by key (group-by :project memories))
                                        text (cons (str (or project "Everywhere") ": " (memory/usage-text (usage project))) (map memory/line found))]
                                    text)
                                  "No memories"))
            "search" (print-lines (map memory/line (memory/search db (home/workspace) text 20)) "No matches")
            "add" (print-lines [(str "Saved " (memory/save! db config {:kind (or kind "preference") :content text
                                                                       :workspace (home/workspace)}))] nil)
            "edit" (do (memory/edit! db config (first args) (str/join " " (rest args))) (print-lines ["Saved"] nil))
            "delete" (do (memory/delete! db (first args)) (cleanup/compact-file! db) (print-lines ["Deleted"] nil))
            "history" (print-lines (for [{:keys [id content replaced-by]} (memory/archived db)]
                                     (str "- " content " (" id (if replaced-by (str ", replaced by " replaced-by) ", removed") ")"))
                                   "Nothing was replaced or removed")
            "restore" (do (memory/restore! db config (first args)) (print-lines ["Restored"] nil))
            (usage! (str "memory list | search WORDS | add [--kind preference|project] TEXT | edit ID TEXT | delete ID\n"
                         "                     | tidy [provider] | history | restore ID"))))))))

;; Skills

(defn- skill-list [db]
  (let [{:keys [skills agents warnings]} (discover/catalog {:db db :config (home/config)} (home/workspace))]
    (print-lines (concat (for [{:keys [name version status author note]} (skill/all db)]
                           (format "%-24s  v%-3d  %-8s  %-5s  %s" name version status author (or note "")))
                         (for [{:keys [name kind origin file]} (concat (vals skills) (vals agents)) :when file]
                           (format "%-24s  %-5s %-8s  %s" name (clojure.core/name kind) (clojure.core/name origin) file)))
                 "No skills")
    (doseq [warning warnings] (render/say "Warning: " warning))
    0))

(defn- skill-show [db name version]
  (let [version (or version (:version (last (skill/versions db name))) (util/fail! (str "No skill " name)))
        files (skill/files db name version)]
    (println (str name " v" version))
    (doseq [[path text] files] (println (str "\n--- " path "\n" text)))
    (doseq [warning (skill/warnings files)] (render/say "Warning, possible prompt injection: " warning))
    0))

(defn- rollback! [db name]
  (let [versions (skill/versions db name)
        current (:version (first (filter #(= "active" (:status %)) versions)))
        target (:version (last (filter #(and (= "retired" (:status %)) (or (nil? current) (< (:version %) current))) versions)))]
    (when-not target (util/fail! "There is no earlier approved version"))
    (skill/activate! db name target)
    (print-lines [(str name " is back at v" target)] nil)))

(defn- drafted [db {:keys [status text error session-id]}]
  (if (= status :done)
    (print-lines (or (seq (for [{:keys [name version]} (skill/all db)
                                :when (= session-id (:source-session (last (skill/versions db name))))
                                :when (= version (:version (last (skill/versions db name))))]
                            (str "Draft " name " v" version ". Review: syzygy skill show " name " " version)))
                     [(str "No draft. " text)])
                 nil)
    (util/fail! (or error "Cancelled"))))

(defn- skills [[action & args]]
  (let [[{:keys [provider note]} [name version :as args]] (parse-options args #{} #{:provider :note})
        usage #(usage! (str "skill list | show NAME [VERSION] | import DIR | approve NAME VERSION | reject NAME VERSION\n"
                            "                    | rollback NAME | disable NAME | draft SESSION [--note TEXT] | improve NAME [--note TEXT]"))
        version (when version (number version "the version"))]
    (when (and (not= action "list") (nil? name)) (usage))
    (case action
      ("draft" "improve")
      (with-runtime {}
        (fn [{:keys [db config] :as ctx}]
          (if (= action "draft")
            (let [source (store/find-session db name)]
              (drafted db (runtime/draft-skill! ctx (or provider (:provider source)) source note)))
            (drafted db (runtime/improve-skill! ctx (runtime/choose-provider config provider) (home/workspace) name note)))))
      (with-db
        (fn [db]
          (case action
            "list" (skill-list db)
            "show" (skill-show db name version)
            "import" (let [{:keys [name version]} (skill/import! db (first args))]
                       (print-lines [(str "Draft " name " v" version ". Review it, then: syzygy skill approve " name " " version)] nil))
            "approve" (do (skill/activate! db name (or version (usage))) (print-lines [(str name " v" version " is active")] nil))
            "reject" (do (skill/reject! db name (or version (usage))) (print-lines ["Rejected"] nil))
            "disable" (do (skill/disable! db name) (print-lines ["Disabled"] nil))
            "rollback" (rollback! db name)
            (usage)))))))

;; Jobs and approvals

(defn- jobs [[action & args]]
  (let [[{:keys [name zone retries schedule]} args] (parse-options args #{} #{:name :zone :retries :schedule})
        usage #(usage! (str "job add [provider] --schedule WHEN [--name NAME] [--zone ZONE] [--retries N] <prompt>\n"
                            "                  | list | runs ID | pause ID | resume ID | cancel ID"))
        id (or (first args) (when-not (= action "list") (usage)))]
    (with-db
      (fn [db]
        (case action
          "add" (let [[provider words] (provider-first args)
                      id (schedule/create! db {:name name :prompt (str/join " " words) :zone zone
                                               :schedule (or schedule (usage))
                                               :retries (some-> retries (number "the retries"))
                                               :provider (runtime/choose-provider (home/config) provider)
                                               :workspace (home/workspace)})]
                  (println (schedule/describe (schedule/job db id)))
                  (when-not (daemon/info) (render/say "Jobs run only while the daemon runs: syzygy daemon start"))
                  0)
          "list" (print-lines (map schedule/describe (schedule/jobs db)) "No jobs")
          "runs" (let [{:keys [zone]} (schedule/job db id)]
                   (print-lines (for [{:keys [scheduled-for attempt status skipped session-id result error]} (schedule/runs db id 20)]
                                  (str (schedule/format-time scheduled-for zone) "  #" attempt "  " status
                                       (when (pos? skipped) (str "  (replaces " skipped " missed)"))
                                       (when session-id (str "  " session-id))
                                       (when-let [text (or result error)] (str "\n  " (util/one-line text 300)))))
                                "No runs"))
          "pause" (do (schedule/pause! db id) (print-lines ["Paused"] nil))
          "resume" (do (schedule/resume! db id) (print-lines [(schedule/describe (schedule/job db id))] nil))
          "cancel" (do (schedule/cancel! db id) (print-lines ["Cancelled"] nil))
          (usage))))))

(defn- approvals [_]
  (with-db
    (fn [db]
      (print-lines (concat (for [{:keys [id session-id session-title name args reason]} (store/awaiting-calls db)]
                             (str id "  " session-id " (" session-title ")\n  " (render/call-line name args) "\n  " reason))
                           (for [{:keys [id session-id session-title args]} (store/awaiting-questions db)]
                             (str id "  " session-id " (" session-title ")\n  asks: " (tool/subject question/tool args)
                                  "\n  syzygy answer " id)))
                   "No pending approvals or questions"))))

(defn- continues []
  (println (if (daemon/info) "Recorded. The daemon continues the session."
               "Recorded. The session continues when the daemon runs: syzygy daemon start"))
  0)

(defn- answer [[id & texts]]
  (when-not id (usage! "answer ID [ANSWER for each question]"))
  (with-db
    (fn [db]
      (let [questions (or (some #(when (= id (:id %)) (get-in % [:args "questions"])) (store/awaiting-questions db))
                          (util/fail! (str "No question is waiting for " id)))]
        (when (if (seq texts) (not= (count texts) (count questions)) (not (util/terminal?)))
          (util/fail! (str "Give one answer for each of the " (count questions) " questions") {:exit 2}))
        (if-let [answers (if (seq texts)
                           (mapv question/parse-answer questions texts)
                           (question/ask-in-terminal questions render/say
                                                     (fn [prompt] (binding [*out* *err*] (print prompt) (flush)) (read-line))))]
          (do (agent/answer-question! {:db db} id answers "user") (continues))
          (util/fail! "Not answered"))))))

(defn- decide [decision args]
  (let [[{:keys [session]} [id & words]] (parse-options args #{:session} #{})]
    (when-not id (usage! (str (name decision) " ID")))
    (with-db
      (fn [db]
        (agent/resolve-approval! {:db db :tools (tool/registry runtime/built-in-tools)}
                                 id {:decision decision :scope (when session :session)
                                     :reason (not-empty (str/join " " words)) :by "user"})
        (continues)))))

(defn- list-tools [[extra]]
  (when extra (usage! "tools"))
  (with-runtime {}
    (fn [{:keys [tools config]}]
      (doseq [[title found] (tool/grouped tools)]
        (println (str "\n" title))
        (doseq [{:keys [name risk description]} found]
          (println (format "  %-20s  %-14s  %s" name (policy/usual config risk) (util/one-line description 110)))))
      0)))

;; Daemon and clients

(defn- show-autostart []
  (println (str "Start at login: " (if (get-in (home/config) [:daemon :autostart]) "on" "off"))))

(defn- daemon [args]
  (let [[{:keys [at-login]} [action value & extra]] (parse-options args #{:at-login} #{})
        usage #(usage! "daemon start | stop | status | run | autostart [on|off]")]
    (when (or extra (and value (not= action "autostart"))) (usage))
    (case action
      "run" (daemon/run-daemon! :at-login at-login)
      "autostart" (do (when value (daemon/autostart! (case value "on" true "off" false (usage)))) (show-autostart) 0)
      "start" (print-lines [(str "Started, pid " (get (daemon/start!) "pid"))] nil)
      "stop" (print-lines [(str "Stopped, pid " (daemon/stop!))] nil)
      "status" (let [{:strs [pid port] :as info} (daemon/info)]
                 (println (if info (str "Running, pid " pid ", http://127.0.0.1:" port) "Not running"))
                 (show-autostart)
                 (if info 0 1))
      (usage))))

(defn- clients [[action & args]]
  (let [[{:keys [scope]} [name]] (parse-options args #{} #{:scope})]
    (with-db
      (fn [db]
        (case action
          "add" (let [{:keys [id token]} (server/add-client! db (or name (usage! "client add NAME [--scope read|control]"))
                                                             (or scope "read"))]
                  (render/say "Client " id ". The token is shown only once:")
                  (print-lines [token] nil))
          "list" (print-lines (for [{:keys [id name scope]} (server/clients db)] (str id "  " scope "  " name)) "No clients")
          "remove" (do (server/remove-client! db name) (print-lines ["Removed"] nil))
          (usage! "client add NAME [--scope read|control] | list | remove ID"))))))

(defn- attach [args]
  (let [[{:keys [after]} [id]] (parse-options args #{} #{:after})
        info (or (daemon/info) (util/fail! "The daemon is not running. Start it with: syzygy daemon start"))
        session (with-db #(:id (store/find-session % (or id (usage! "attach SESSION [--after EVENT]")))))]
    (attach/run! info session (if after (number after "the event") 0))))

(defn- verify [[provider & extra]]
  (when extra (usage! "verify [provider]"))
  (with-db #(verify/run! % (if provider [(runtime/choose-provider {} provider)] (keys provider/providers)))))

(def commands
  {"chat" chat "run" run "session" session "worktree" worktrees "cleanup" cleanup-command "tools" list-tools "answer" answer "memory" memories "skill" skills "job" jobs
   "approvals" approvals "approve" #(decide :approve %) "deny" #(decide :deny %)
   "daemon" daemon "client" clients "attach" attach "verify" verify})

(defn run-command [command args] ((commands command) args))
