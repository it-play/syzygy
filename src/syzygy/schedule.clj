(ns syzygy.schedule
  "Scheduled jobs. Each occurrence is recorded before it runs, under a key that can exist only
  once, so a restart never runs the same occurrence twice."
  (:require [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.tool :as tool]
            [syzygy.util :as util])
  (:import [java.time Instant LocalDate LocalDateTime LocalTime ZoneId ZonedDateTime]
           [java.time.format DateTimeFormatter]))

;; Schedules

(defn zone-of [text]
  (try (if (str/blank? text) (ZoneId/systemDefault) (ZoneId/of text))
       (catch Exception _ (util/fail! (str "Unknown time zone: " text)))))

(def ^:private unit-ms {"s" 1000 "m" 60000 "h" 3600000 "d" 86400000})

(defn- duration [text]
  (if-let [[_ n unit] (re-matches #"(\d{1,6})\s*([smhd])" text)]
    (* (parse-long n) (unit-ms unit))
    (util/fail! (str "Use a duration such as 30m, 2h or 1d, not " text))))

(def ^:private names
  (merge (zipmap ["sun" "mon" "tue" "wed" "thu" "fri" "sat"] (range))
         (zipmap ["jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"] (range 1 13))))

(defn- cron-field [text low high]
  (let [number (fn [s] (let [n (or (names s) (parse-long s))]
                         (if (and n (<= low n high)) n (util/fail! (str "Invalid value in cron expression: " text)))))]
    (into (sorted-set)
          (mapcat (fn [part]
                    (let [[_ a b step] (or (re-matches #"(\*|[a-z0-9]+)(?:-([a-z0-9]+))?(?:/(\d+))?" part)
                                           (util/fail! (str "Invalid cron field: " text)))
                          from (if (= a "*") low (number a))
                          to (cond b (number b) (or (= a "*") step) high :else from)]
                      (range from (inc to) (max 1 (or (some-> step parse-long) 1))))))
          (str/split (str/lower-case text) #","))))

(defn- cron [expression]
  (let [fields (str/split (str/trim expression) #"\s+")]
    (when-not (= 5 (count fields))
      (util/fail! "A cron expression has five fields: minute hour day month weekday"))
    (let [[minute hour day month weekday] fields]
      {:minutes (cron-field minute 0 59) :hours (cron-field hour 0 23)
       :days (cron-field day 1 31) :months (cron-field month 1 12)
       :weekdays (into #{} (map #(mod % 7)) (cron-field weekday 0 7))
       ;; When both day fields are restricted, cron runs if either one matches.
       :either? (not (or (str/starts-with? day "*") (str/starts-with? weekday "*")))})))

(defn- next-cron [{:keys [minutes hours days months weekdays either?]} ^ZoneId zone after]
  (let [start (.toLocalDate (.atZone (Instant/ofEpochMilli after) zone))
        day? (fn [^LocalDate date]
               (let [by-day (contains? days (.getDayOfMonth date))
                     by-weekday (contains? weekdays (mod (.getValue (.getDayOfWeek date)) 7))]
                 (and (contains? months (.getMonthValue date))
                      (if either? (or by-day by-weekday) (and by-day by-weekday)))))]
    (first (for [offset (range (* 366 5))
                 :let [date (.plusDays start offset)]
                 :when (day? date)
                 hour hours, minute minutes
                 ;; A time skipped by daylight saving moves forward by the length of the gap.
                 :let [millis (.toEpochMilli (.toInstant (ZonedDateTime/of date (LocalTime/of hour minute) zone)))]
                 :when (> millis after)]
             millis))))

(defn parse
  "Read a schedule: in 30m | at 2026-12-27T09:00 | every 2h | 0 9 * * mon-fri"
  [text zone now]
  (let [text (str/trim text)
        [_ word rest] (re-matches #"(?i)(in|at|every)\s+(.+)" text)]
    (case (some-> word str/lower-case)
      "in" {:type "once" :at (+ now (duration rest)) :text text}
      "at" {:type "once" :text text
            :at (try (.toEpochMilli (.toInstant (.atZone (LocalDateTime/parse (str/replace rest " " "T")) ^ZoneId zone)))
                     (catch Exception _ (util/fail! (str "Use a time such as 2026-12-27T09:00, not " rest))))}
      "every" (let [ms (duration rest)]
                (when (< ms 60000) (util/fail! "The shortest interval is one minute"))
                {:type "every" :ms ms :anchor now :text text})
      (do (cron text) {:type "cron" :text text}))))

(defn next-time
  "The first occurrence after a point in time, or nil."
  [{:strs [type at ms anchor text]} zone after]
  (case type
    "once" (when (> at after) at)
    "every" (+ anchor (* ms (inc (Math/floorDiv (long (- after anchor)) (long ms)))))
    "cron" (next-cron (cron text) zone after)))

;; Jobs

(defn format-time [millis zone]
  (when millis
    (.format (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm VV") (.atZone (Instant/ofEpochMilli millis) (zone-of zone)))))

(defn create! [db {:keys [name prompt provider workspace schedule zone retries]}]
  (let [now (util/now), zone (zone-of zone)
        spec (util/from-json (util/to-json (parse schedule zone now)))
        next-run (or (next-time spec zone now) (util/fail! "The schedule has no future occurrence"))
        id (util/new-id "j")]
    (when (str/blank? prompt) (util/fail! "A job needs a prompt"))
    (db/insert! db :jobs {:id id :name (util/one-line (or name prompt) 60) :prompt prompt :provider provider
                          :workspace (str workspace) :schedule (util/to-json spec) :zone (str zone)
                          :status "active" :max-retries (or retries 0) :next-run-at next-run :created-at now})
    id))

(defn- parse-job [job] (update job :schedule util/from-json))
(defn jobs [db] (map parse-job (db/query db "SELECT * FROM jobs ORDER BY created_at")))

(defn job [db id]
  (parse-job (or (db/query-one db "SELECT * FROM jobs WHERE id = ?" id) (util/fail! (str "No job " id)))))

(defn describe [{:keys [id name status schedule zone next-run-at]}]
  (str id "  " status "  " (get schedule "text") "  next " (or (format-time next-run-at zone) "-") "  " name))

(defn pause! [db id] (job db id) (db/exec! db "UPDATE jobs SET status = 'paused' WHERE id = ? AND status = 'active'" id))

(defn resume!
  "Continue with the next occurrence. Those that passed while the job was paused are not run."
  [db id]
  (let [{:keys [schedule zone]} (job db id)
        next-run (or (next-time schedule (zone-of zone) (util/now)) (util/fail! "The schedule has no future occurrence"))]
    (db/exec! db "UPDATE jobs SET status = 'active', next_run_at = ? WHERE id = ?" next-run id)))

(defn cancel! [db id]
  (job db id)
  (db/with-tx db
    (db/exec! db "UPDATE jobs SET status = 'cancelled', next_run_at = NULL WHERE id = ?" id)
    (db/exec! db "UPDATE job_runs SET status = 'cancelled', finished_at = ? WHERE job_id = ? AND status = 'queued'"
              (util/now) id)))

(defn runs [db job-id limit]
  (db/query db "SELECT * FROM job_runs WHERE job_id = ? ORDER BY scheduled_for DESC, attempt DESC LIMIT ?" job-id limit))

;; Occurrences

(defn- latest-due
  "The newest occurrence that is due and how many older ones it replaces."
  [{:keys [schedule zone next-run-at]} now]
  (let [zone (zone-of zone)]
    (loop [due next-run-at, skipped 0]
      (let [following (next-time schedule zone due)]
        (if (and following (<= following now) (< skipped 100000))
          (recur following (inc skipped))
          [due skipped])))))

(defn queue-due!
  "Record the due occurrences and move each job on, in one transaction. After downtime only the
  newest missed occurrence runs, and only if it is not older than catch-up-ms."
  [db now catch-up-ms]
  (db/with-tx db
    (doseq [{:keys [id schedule zone] :as job}
            (map parse-job (db/query db "SELECT * FROM jobs WHERE status = 'active' AND next_run_at <= ?" now))]
      (let [[due skipped] (latest-due job now)
            busy? (db/query-one db "SELECT 1 FROM job_runs WHERE job_id = ? AND status IN ('queued', 'running', 'awaiting')" id)
            [status error] (cond
                             (> (- now due) catch-up-ms) ["missed" "Syzygy was not running at the scheduled time"]
                             busy? ["skipped" "The previous run had not finished"]
                             :else ["queued" nil])
            following (next-time schedule (zone-of zone) (max now due))]
        (db/exec! db "INSERT OR IGNORE INTO job_runs(id, job_id, scheduled_for, status, skipped, error, run_at, finished_at)
                      VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
                  (util/new-id "r") id due status skipped error now (when-not (= status "queued") now))
        (db/exec! db "UPDATE jobs SET next_run_at = ?, status = ? WHERE id = ?"
                  following (if following "active" "finished") id)))))

(defn claim-run!
  "Take the next queued run. Returns it with its job, or nil."
  [db now]
  (db/with-tx db
    (when-let [{:keys [id job-id]} (db/query-one db "SELECT * FROM job_runs WHERE status = 'queued' AND run_at <= ?
                                                     ORDER BY run_at LIMIT 1" now)]
      (db/exec! db "UPDATE job_runs SET status = 'running', started_at = ? WHERE id = ?" now id)
      (assoc (db/query-one db "SELECT * FROM job_runs WHERE id = ?" id) :job (job db job-id)))))

(defn link-run! [db run-id session-id]
  (db/exec! db "UPDATE job_runs SET session_id = ? WHERE id = ?" session-id run-id))

(defn- changed-something?
  "True when a run, or a subagent it started, began any call that is not read-only."
  [db session-id]
  (some? (db/query-one db "WITH RECURSIVE tree(id) AS (
                             SELECT ? UNION SELECT s.id FROM sessions s JOIN tree ON s.parent_id = tree.id)
                           SELECT 1 FROM tool_calls WHERE session_id IN (SELECT id FROM tree)
                           AND started_at IS NOT NULL AND coalesce(risk, '') <> 'read'" session-id)))

(def ^:private retryable #{"timeout" "network" "provider" "invalid-reply" "usage-limit"})

(defn settle-run!
  "Copy the outcome of a turn to its run. A failure is retried only when the job allows it, the
  error may pass and nothing was changed."
  [db run-id {:keys [status turn-id text error error-type]}]
  (db/with-tx db
    (let [{:keys [job-id scheduled-for attempt session-id]} (db/query-one db "SELECT * FROM job_runs WHERE id = ?" run-id)
          {:keys [max-retries] job-status :status} (job db job-id)
          now (util/now)]
      (db/exec! db "UPDATE job_runs SET status = ?, turn_id = ?, result = ?, error = ?, finished_at = ? WHERE id = ?"
                (name status) turn-id text error (when-not (= status :awaiting) now) run-id)
      (when (and (= status :error) (<= attempt max-retries) (not= job-status "cancelled")
                 (contains? retryable (some-> error-type name))
                 (not (changed-something? db session-id)))
        (db/insert! db :job_runs {:id (util/new-id "r") :job-id job-id :scheduled-for scheduled-for
                                  :attempt (inc attempt) :status "queued"
                                  :run-at (+ now (* 60000 (long (Math/pow 4 (dec attempt)))))})))))

(defn interrupt-runs!
  "Close runs that a stopped daemon left behind. They are not run again."
  [db]
  (db/exec! db "UPDATE job_runs SET status = 'interrupted', error = ?, finished_at = ? WHERE status = 'running'"
            "Syzygy stopped during this run" (util/now)))

;; Tools

(def ^:private schedule-create
  {:name "schedule_create" :group :jobs :risk :admin
   :description "Schedule a prompt to run later in its own session, without this conversation. Needs the daemon (syzygy daemon start)."
   :schema (tool/object "name" (tool/string "Short name")
                        "prompt" (tool/string "Complete instructions for the run")
                        "schedule" (tool/string "in 30m | at 2026-12-27T09:00 | every 2h | cron such as 0 9 * * mon-fri")
                        "zone?" (tool/string "IANA time zone; defaults to the local zone")
                        "retries?" (tool/integer "Retries after a temporary failure, 0 by default" 0 5))
   :subject #(str (get % "schedule") ": " (get % "prompt"))
   :run (fn [{:keys [db session]} {:strs [name prompt schedule zone retries]}]
          (let [id (create! db {:name name :prompt prompt :schedule schedule :zone zone :retries retries
                                :provider (:provider session) :workspace (:workspace session)})]
            (str "Created. " (describe (job db id)))))})

(def ^:private schedule-list
  {:name "schedule_list" :group :jobs :risk :read :parallel? true
   :description "List scheduled jobs and the result of their last run."
   :schema (tool/object)
   :run (fn [{:keys [db]} _]
          (or (not-empty (str/join "\n" (for [{:keys [id] :as job} (jobs db)
                                              :let [{:keys [status result error]} (first (runs db id 1))]]
                                          (str (describe job)
                                               (when status (str "\n  last run " status ": " (util/one-line (or result error) 200)))))))
              "No jobs"))})

(def ^:private schedule-cancel
  {:name "schedule_cancel" :group :jobs :risk :admin
   :description "Cancel a scheduled job."
   :schema (tool/object "id" (tool/string "Job id"))
   :subject #(get % "id")
   :run (fn [{:keys [db]} {:strs [id]}] (cancel! db id) (str "Cancelled " id))})

(def tools [schedule-create schedule-list schedule-cancel])
