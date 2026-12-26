(ns syzygy.cleanup
  "Deletes what has not been used for a while, 30 days by default. This covers conversations with
  their subagents, worktrees and search entries, old results of jobs, replaced memories, rejected
  skill drafts, events, logs and temporary files. Afterwards the database file is rewritten, so that
  deleted text is not left in free pages.

  Kept in any case: pinned sessions, sessions that wait for a decision, saved memories, approved
  skills, active jobs, and worktrees with work that exists nowhere else, together with their session."
  (:refer-clojure :exclude [run!])
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.store :as store]
            [syzygy.util :as util]
            [syzygy.worktree :as worktree])
  (:import [java.io File RandomAccessFile]
           [java.nio.file Files]
           [java.time Instant]))

(def ^:private day-ms (* 24 60 60 1000))

(defn- tree [db session-id]
  (map :id (db/query db "WITH RECURSIVE tree(id) AS (
                           SELECT ? UNION SELECT s.id FROM sessions s JOIN tree ON s.parent_id = tree.id)
                         SELECT id FROM tree" session-id)))

(defn- in-list [ids] (str "(" (str/join "," (repeat (count ids) "?")) ")"))

(defn delete-session!
  "Delete a session with everything that belongs to it. Returns nil, or why it was kept."
  [db session-id]
  (let [ids (vec (tree db session-id))
        query-ids (fn [f sql] (apply f db (str sql (in-list ids)) ids))]
    (or (when (seq (query-ids db/query "SELECT 1 FROM turns WHERE status = 'running' AND session_id IN ")) "it is running")
        (some (fn [{:keys [id path] :as worktree}]
                (when-let [reason (worktree/remove! db worktree)] (str "worktree " id " at " path " has " reason)))
              (keep #(worktree/of-session db %) ids))
        (db/with-tx db
          (query-ids db/exec! "DELETE FROM skill_uses WHERE session_id IN ")
          (query-ids db/exec! "UPDATE memories SET source_session = NULL, source_message = NULL WHERE source_session IN ")
          (query-ids db/exec! "UPDATE memory_archive SET source_session = NULL WHERE source_session IN ")
          (query-ids db/exec! "UPDATE skill_versions SET source_session = NULL WHERE source_session IN ")
          (query-ids db/exec! "UPDATE job_runs SET result = NULL, error = NULL, turn_id = NULL WHERE session_id IN ")
          (store/delete-session! db session-id)
          nil))))

(defn compact-file!
  "Rewrite the database without the space that deleted rows used. Another process may be using it.
  Then this is left for the next time; deleted rows have been overwritten in any case."
  [db]
  (try
    (db/query db "PRAGMA temp_store = MEMORY")
    (db/query db "PRAGMA wal_checkpoint(TRUNCATE)")
    (db/exec! db "VACUUM")
    (db/query db "PRAGMA wal_checkpoint(TRUNCATE)")
    true
    (catch java.sql.SQLException _ false)))

(def ^:private idle
  "Top-level sessions that nobody uses. An unfinished decision keeps a session."
  "SELECT s.* FROM sessions s WHERE s.parent_id IS NULL AND s.pinned = 0 AND s.updated_at < ?
   AND NOT EXISTS (SELECT 1 FROM turns t WHERE t.session_id = s.id AND t.status IN ('running', 'awaiting'))
   ORDER BY s.updated_at")

(defn expiring
  "Sessions that will be deleted within some days."
  [db config within-days]
  (let [{:keys [enabled days]} (:cleanup config)]
    (when enabled (db/query db idle (- (util/now) (* (- days within-days) day-ms))))))

(defn days-left [config {:keys [pinned updated-at]}]
  (let [{:keys [enabled days]} (:cleanup config)]
    (when (and enabled (zero? pinned))
      (max 0 (- days (quot (- (util/now) updated-at) day-ms))))))

(def ^:private old-rows
  "What is deleted by age: a name, the table and the condition."
  [["job runs" "job_runs" "finished_at < ? AND status <> 'awaiting'"]
   ["finished jobs" "jobs" "status IN ('finished', 'cancelled') AND created_at < ? AND NOT EXISTS (SELECT 1 FROM job_runs r WHERE r.job_id = jobs.id)"]
   ["replaced memories" "memory_archive" "archived_at < ?"]
   ["rejected skill drafts" "skill_versions" "status = 'rejected' AND decided_at < ?"]])

(defn- count-rows [db [_ table condition] before]
  (:n (db/query-one db (str "SELECT count(*) AS n FROM " table " WHERE " condition) before)))

(defn- own-folder? [^File file] (and (.isDirectory file) (not (Files/isSymbolicLink (.toPath file)))))

(defn- sweep-skill-files!
  "Delete folders of skill versions that are no longer on record. Only what looks like such a folder
  is touched, because users may put files of their own here."
  [db deleted]
  (doseq [{:keys [name version]} deleted] (home/delete-tree! (home/path "skills" name (str version))))
  (let [known (set (map (juxt :name (comp str :version)) (db/query db "SELECT name, version FROM skill_versions")))]
    (doseq [^File skill (.listFiles (home/path "skills")) :when (own-folder? skill)]
      (doseq [^File version (.listFiles skill)
              :when (and (own-folder? version) (re-matches #"\d+" (.getName version))
                         (not (known [(.getName skill) (.getName version)]))
                         ;; A draft that is being written has a folder before it has a row.
                         (< (.lastModified version) (- (util/now) day-ms)))]
        (home/delete-tree! version))
      ;; Only succeeds when nothing is left inside.
      (.delete skill))))

(defn- trim-log!
  "Drop old lines from the log of the daemon, which keeps writing to the same file."
  [before]
  (let [file (home/path "daemon.log")]
    (when (.isFile file)
      (let [recent? (fn [line] (when-let [at (try (Instant/parse (first (str/split line #" " 2))) (catch Exception _ nil))]
                                 (>= (.toEpochMilli ^Instant at) before)))
            lines (str/split-lines (slurp file)), kept (drop-while (complement recent?) lines)]
        (when (< (count kept) (count lines))
          (with-open [out (RandomAccessFile. file "rw")]
            (.setLength out 0)
            (.write out (.getBytes (str/join (map #(str % "\n") kept)) "UTF-8"))))))))

(defn- old-worktrees
  "Worktrees that a killed process left behind or whose session is gone. Those of idle sessions go
  after a day when nothing is in them; removing the rest is up to delete-session!."
  [db]
  (filter (fn [{:keys [session-id]}]
            (let [{:keys [updated-at]} (store/session db session-id)]
              (and (or (nil? updated-at) (< updated-at (- (util/now) day-ms)))
                   (not-any? #(store/active-turn db %) (tree db session-id)))))
          (worktree/all db)))

(defn run!
  "Delete what is older than the configured number of days. With :preview nothing is changed.
  Returns {:deleted {name count} :kept [text]}."
  [{:keys [db config]} & {:keys [preview]}]
  (let [before (- (util/now) (* day-ms (get-in config [:cleanup :days])))
        kept (atom [])
        attempt (fn [label f] (if-let [reason (try (f) (catch Exception e (str "an error: " (ex-message e))))]
                                (do (swap! kept conj (str label ": " reason)) false)
                                true))
        sessions (db/query db idle before)]
    (if preview
      {:deleted (into (array-map "sessions" (count sessions)) (for [[label :as rows] old-rows] [label (count-rows db rows before)]))
       :kept (vec (for [{:keys [id]} sessions, child (tree db id)
                        :let [worktree (worktree/of-session db child), reason (when worktree (worktree/unsaved worktree))] :when reason]
                    (str id ": worktree " (:id worktree) " at " (:path worktree) " has " reason)))}
      (let [worktrees (count (filterv #(attempt (str "Worktree " (:id %)) (fn [] (worktree/remove! db %))) (old-worktrees db)))
            ;; Reported once, together with its session.
            _ (reset! kept [])
            drafts (db/query db "SELECT name, version FROM skill_versions WHERE status = 'rejected' AND decided_at < ?" before)
            deleted (count (filterv #(attempt (:id %) (fn [] (delete-session! db (:id %)))) sessions))
            rows (vec (for [[label table condition] old-rows]
                        [label (db/exec! db (str "DELETE FROM " table " WHERE " condition) before)]))
            _ (doseq [{:keys [id path] :as worktree} (worktree/all db) :when (nil? (store/session db (:session-id worktree)))]
                (swap! kept conj (str "Worktree " id " at " path " has " (worktree/unsaved worktree))))
            result (into (array-map "sessions" deleted "worktrees" worktrees) rows)]
        (sweep-skill-files! db drafts)
        (trim-log! before)
        (home/sweep-temp!)
        (when (some pos? (vals result)) (compact-file! db))
        {:deleted result :kept @kept}))))

(defn summary [{:keys [deleted]}]
  (or (not-empty (str/join ", " (for [[label n] deleted :when (pos? n)] (str n " " label)))) "nothing"))

(defn run-if-due!
  "Clean up at most once a day, whichever process gets there first."
  [{:keys [db config] :as ctx}]
  (when (and (get-in config [:cleanup :enabled]) (store/claim-task! db "cleanup" day-ms))
    (let [result (run! ctx)]
      (store/finish-task! db "cleanup" (summary result))
      result)))
