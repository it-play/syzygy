(ns syzygy.commands
  "The commands that need the database. syzygy.cli loads this namespace only when one is used."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.attach :as attach]
            [syzygy.chat :as chat]
            [syzygy.daemon :as daemon]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.memory :as memory]
            [syzygy.provider :as provider]
            [syzygy.render :as render]
            [syzygy.runtime :as runtime]
            [syzygy.schedule :as schedule]
            [syzygy.server :as server]
            [syzygy.skill :as skill]
            [syzygy.store :as store]
            [syzygy.util :as util]
            [syzygy.verify :as verify]))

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

(defn- terminal? []
  (when-let [console (System/console)]
    ;; Since Java 22 a console exists even without a terminal.
    (try (.isTerminal console) (catch IllegalArgumentException _ true))))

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
  (let [[{:keys [resume]} [provider & extra]] (parse-options args #{} #{:resume})]
    (when extra (usage! "chat [provider] [--resume ID]"))
    (with-runtime {:approve (chat/approver)}
      (fn [ctx]
        (chat/run! ctx {:provider (when-not resume (runtime/choose-provider (:config ctx) provider))
                        :workspace (home/workspace) :session-id resume})))))

(defn- run [args]
  (let [[{:keys [session]} args] (parse-options args #{} #{:session})
        [provider words] (provider-first args)
        prompt (if (= ["-"] words) (slurp *in*) (str/join " " words))]
    (when (str/blank? prompt) (usage! "run [provider] [--session ID] <prompt>"))
    (with-runtime {:approve (if (and (terminal?) (not= ["-"] words)) (chat/approver) runtime/unattended)}
      (fn [{:keys [db config] :as ctx}]
        (let [id (if session
                   (:id (store/find-session db session))
                   (store/create-session! db {:provider (runtime/choose-provider config provider)
                                              :workspace (home/workspace)}))
              result (chat/with-interrupt (assoc ctx :on-event (render/printer id)) #(agent/run-turn! % id prompt))]
          (render/say "Session " id)
          (if (= :done (:status result)) 0 1))))))

(defn- session [[action id & extra]]
  (with-db
    (fn [db]
      (let [find #(store/find-session db (or id (usage! (str "session " action " ID"))))]
        (when extra (usage! "session list | show ID | cancel ID | delete ID"))
        (case action
          "list" (print-lines (for [{:keys [id kind provider status title]}
                                    (store/sessions db {:kinds ["chat" "job" "review"] :limit 50})]
                                (format "%s  %-6s  %-8s  %-11s  %s" id kind provider (or status "-") (or title "")))
                              "No sessions")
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
          "delete" (do (store/delete-session! db (:id (find))) (print-lines ["Deleted"] nil))
          (usage! "session list | show ID | cancel ID | delete ID"))))))

;; Memory

(defn- memories [[action & args]]
  (let [[{:keys [kind]} args] (parse-options args #{} #{:kind})
        text (str/join " " args)]
    (with-db
      (fn [db]
        (case action
          "list" (print-lines (for [{:keys [project] :as m} (memory/all db)]
                                (str (memory/line m) (when project (str "  [" project "]"))))
                              "No memories")
          "search" (print-lines (map memory/line (memory/search db (home/workspace) text 20)) "No matches")
          "add" (print-lines [(str "Saved " (memory/save! db {:kind (or kind "preference") :content text
                                                              :workspace (home/workspace)}))] nil)
          "edit" (do (memory/edit! db (first args) (str/join " " (rest args))) (print-lines ["Saved"] nil))
          "delete" (do (memory/delete! db (first args)) (print-lines ["Deleted"] nil))
          (usage! "memory list | search WORDS | add [--kind preference|project] TEXT | edit ID TEXT | delete ID"))))))

;; Skills

(defn- skill-list [db]
  (print-lines (for [{:keys [name version status author note]} (skill/all db)]
                 (format "%-24s  v%-3d  %-8s  %-5s  %s" name version status author (or note "")))
               "No skills"))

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
      (print-lines (for [{:keys [id session-id session-title name args reason]} (store/awaiting-calls db)]
                     (str id "  " session-id " (" session-title ")\n  " (render/call-line name args) "\n  " reason))
                   "No pending approvals"))))

(defn- decide [decision args]
  (let [[{:keys [session]} [id & words]] (parse-options args #{:session} #{})]
    (when-not id (usage! (str (name decision) " ID")))
    (with-db
      (fn [db]
        (agent/resolve-approval! {:db db} id {:decision decision :scope (when session :session)
                                              :reason (not-empty (str/join " " words)) :by "user"})
        (println (if (daemon/info) "Recorded. The daemon continues the session."
                     "Recorded. The session continues when the daemon runs: syzygy daemon start"))
        0))))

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
  {"chat" chat "run" run "session" session "memory" memories "skill" skills "job" jobs
   "approvals" approvals "approve" #(decide :approve %) "deny" #(decide :deny %)
   "daemon" daemon "client" clients "attach" attach "verify" verify})

(defn run-command [command args] ((commands command) args))
