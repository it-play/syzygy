(ns syzygy.store
  "Sessions, turns, messages, tool calls and events."
  (:require [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.util :as util])
  (:import [java.lang ProcessHandle]))

;; Sessions

(defn create-session! [db {:keys [kind title provider workspace parent-id depth agent model]}]
  (let [id (util/new-id "s"), now (util/now)]
    (db/insert! db :sessions
                {:id id :kind (or kind "chat") :title (some-> title (util/one-line 80))
                 :provider provider :workspace (str workspace) :parent-id parent-id
                 :depth (or depth 0) :agent agent :model model :boundary (util/random-hex 6)
                 :created-at now :updated-at now})
    id))

(defn session [db id] (db/query-one db "SELECT * FROM sessions WHERE id = ?" id))

(defn find-session
  "Find a session by id or by an unambiguous start of its id."
  [db prefix]
  (let [found (db/query db "SELECT * FROM sessions WHERE substr(id, 1, ?) = ? LIMIT 2"
                        (count prefix) prefix)]
    (cond
      (str/blank? prefix) (util/fail! "Give a session id")
      (empty? found) (util/fail! (str "No session " prefix))
      (next found) (util/fail! (str prefix " matches more than one session"))
      :else (first found))))

(defn sessions [db {:keys [kinds limit]}]
  (apply db/query db
         (str "SELECT s.*, (SELECT status FROM turns t WHERE t.session_id = s.id
                            ORDER BY started_at DESC, rowid DESC LIMIT 1) AS status
               FROM sessions s WHERE kind IN ("
              (str/join "," (repeat (count kinds) "?")) ") ORDER BY updated_at DESC LIMIT ?")
         (concat kinds [(or limit 20)])))

(defn delete-session! [db id]
  (db/with-tx db
    (when (db/query-one db "SELECT 1 FROM turns WHERE session_id = ? AND status = 'running'" id)
      (util/fail! "The session is running. Cancel it first."))
    (db/exec! db "DELETE FROM sessions WHERE id = ?" id)))

(defn set-prompt! [db id text meta]
  (db/exec! db "UPDATE sessions SET prompt = ?, prompt_meta = ? WHERE id = ?"
            text (util/to-json meta) id))

(defn taint! [db id] (db/exec! db "UPDATE sessions SET tainted = 1 WHERE id = ?" id))

(defn grant! [db id subject]
  (db/exec! db "INSERT OR IGNORE INTO grants(session_id, subject) VALUES (?, ?)" id subject))

(defn granted? [db id subject]
  (some? (db/query-one db "SELECT 1 FROM grants WHERE session_id = ? AND subject = ?" id subject)))

;; Events

(defn add-event! [db session-id turn-id type data]
  (let [now (util/now)
        row (db/query-one db "INSERT INTO events(session_id, turn_id, type, data, created_at)
                              VALUES (?, ?, ?, ?, ?) RETURNING seq"
                          session-id turn-id type (util/to-json data) now)]
    {:seq (:seq row) :session-id session-id :turn-id turn-id :type type :data data :created-at now}))

(defn events-after [db session-id after limit]
  (map #(update % :data util/from-json)
       (db/query db "SELECT * FROM events WHERE session_id = ? AND seq > ? ORDER BY seq LIMIT ?"
                 session-id after limit)))

(defn last-event-seq [db session-id]
  (or (:seq (db/query-one db "SELECT max(seq) AS seq FROM events WHERE session_id = ?" session-id)) 0))

(defn prune-events! [db days]
  (db/exec! db "DELETE FROM events WHERE created_at < ?"
            (- (util/now) (* days 24 60 60 1000))))

;; Turns. The owner is the process that is running a turn. A turn whose owner is gone was interrupted.

(defn- start-millis [^ProcessHandle handle]
  (let [start (.startInstant (.info handle))]
    (if (.isPresent start) (.toEpochMilli ^java.time.Instant (.get start)) 0)))

(def ^:private self
  (delay (let [handle (ProcessHandle/current)] {:pid (.pid handle) :started (start-millis handle)})))

(defn owner-alive? [{:keys [owner-pid owner-started]}]
  (let [handle (ProcessHandle/of (or owner-pid -1))]
    (and (.isPresent handle)
         (.isAlive ^ProcessHandle (.get handle))
         (= owner-started (start-millis (.get handle))))))

(defn turn [db id] (db/query-one db "SELECT * FROM turns WHERE id = ?" id))

(defn last-turn [db session-id]
  (db/query-one db "SELECT * FROM turns WHERE session_id = ? ORDER BY started_at DESC, rowid DESC LIMIT 1"
                session-id))

(defn active-turn [db session-id]
  (db/query-one db "SELECT * FROM turns WHERE session_id = ? AND status IN ('running', 'awaiting')"
                session-id))

(defn start-turn!
  "Record a user message and claim the session for this process."
  [db session-id content meta]
  (db/with-tx db
    (when (active-turn db session-id)
      (util/fail! "The session already has a turn in progress" {:reason :busy}))
    ;; Calls left over from an interrupted turn will never run once the conversation moves on.
    (db/exec! db "UPDATE tool_calls SET status = 'cancelled', result = ?, finished_at = ?
                  WHERE session_id = ? AND status IN ('requested', 'awaiting', 'approved')"
              "Not executed: the turn ended first." (util/now) session-id)
    (let [id (util/new-id "t"), now (util/now)]
      (db/insert! db :turns {:id id :session-id session-id :status "running"
                             :owner-pid (:pid @self) :owner-started (:started @self) :started-at now})
      (db/insert! db :messages {:session-id session-id :turn-id id :role "user" :content content
                                :meta (some-> meta util/to-json) :created-at now})
      (db/exec! db "UPDATE sessions SET updated_at = ?, title = coalesce(title, ?) WHERE id = ?"
                now (util/one-line content 60) session-id)
      id)))

(defn reclaim-turn!
  "Take over a suspended or interrupted turn. Returns false when it cannot be continued."
  [db id]
  (db/with-tx db
    (let [{:keys [session-id status]} (turn db id)]
      (and (contains? #{"awaiting" "interrupted"} status)
           (= id (:id (last-turn db session-id)))
           (= 1 (db/exec! db "UPDATE turns SET status = 'running', owner_pid = ?, owner_started = ?,
                              cancel_requested = 0, error = NULL, error_type = NULL, finished_at = NULL
                              WHERE id = ? AND status = ?"
                          (:pid @self) (:started @self) id status))))))

(defn suspend-turn! [db id]
  (db/exec! db "UPDATE turns SET status = 'awaiting' WHERE id = ? AND status = 'running'" id))

(defn finish-turn! [db id status {:keys [error-type error]}]
  (db/with-tx db
    (when (not= status "interrupted")
      (db/exec! db "UPDATE tool_calls SET status = 'cancelled', result = ?, finished_at = ?
                    WHERE turn_id = ? AND status IN ('requested', 'awaiting', 'approved')"
                "Not executed: the turn ended first." (util/now) id))
    (db/exec! db "UPDATE turns SET status = ?, error_type = ?, error = ?, finished_at = ? WHERE id = ?"
              status (some-> error-type name) error (util/now) id)))

(defn add-usage! [db turn-id {:keys [input cached output]}]
  (db/exec! db "UPDATE turns SET steps = steps + 1, input_tokens = input_tokens + ?,
                cached_tokens = cached_tokens + ?, output_tokens = output_tokens + ? WHERE id = ?"
            (or input 0) (or cached 0) (or output 0) turn-id))

(defn add-tokens!
  "Count what a tool used at the provider."
  [db turn-id {:keys [input cached output]}]
  (db/exec! db "UPDATE turns SET input_tokens = input_tokens + ?, cached_tokens = cached_tokens + ?, output_tokens = output_tokens + ? WHERE id = ?"
            (or input 0) (or cached 0) (or output 0) turn-id))

(defn request-cancel! [db session-id]
  (pos? (db/exec! db "UPDATE turns SET cancel_requested = 1
                      WHERE session_id = ? AND status IN ('running', 'awaiting')" session-id)))

(defn recover!
  "Mark turns whose process is gone as interrupted. A tool that was running may or may not have
  finished, so its call becomes 'unknown' and is never run again."
  [db]
  (vec
   (for [{:keys [id session-id] :as turn} (db/query db "SELECT * FROM turns WHERE status = 'running'")
         :when (not (owner-alive? turn))]
     (db/with-tx db
       (db/exec! db "UPDATE tool_calls SET status = 'unknown', finished_at = ?, result = ?
                     WHERE turn_id = ? AND status = 'running'"
                 (util/now)
                 (str "Syzygy stopped while this call was running. It may have completed, partly "
                      "completed or not run. It was not retried. Check the actual state first.")
                 id)
       (finish-turn! db id "interrupted" {:error-type :interrupted
                                          :error "Syzygy stopped during this turn"})
       (add-event! db session-id id "turn.finished" {:status "interrupted"})
       id))))

;; Messages and tool calls

(defn messages [db session-id]
  (map #(update % :meta util/from-json)
       (db/query db "SELECT * FROM messages WHERE session_id = ? AND active = 1
                     ORDER BY role <> 'summary', id" session-id)))

(defn recent-inputs
  "What the user wrote in conversations lately, the latest last."
  [db limit]
  (reverse (map :content (db/query db "SELECT m.content FROM messages m JOIN sessions s ON s.id = m.session_id
                                       WHERE m.role = 'user' AND s.kind = 'chat' ORDER BY m.id DESC LIMIT ?" limit))))

(defn- parse-call [call] (some-> call (update :args util/from-json)))

(defn tool-call [db id]
  (parse-call (db/query-one db "SELECT * FROM tool_calls WHERE id = ?" id)))

(defn calls-by-message [db session-id]
  (group-by :message-id
            (map parse-call
                 (db/query db "SELECT * FROM tool_calls WHERE session_id = ? AND message_id IS NOT NULL
                               ORDER BY message_id, position" session-id))))

(defn open-calls
  "Calls of a turn that still need a decision or an execution."
  [db turn-id]
  (map parse-call
       (db/query db "SELECT * FROM tool_calls WHERE turn_id = ? AND parent_call IS NULL
                     AND status IN ('requested', 'awaiting', 'approved') ORDER BY message_id, position"
                 turn-id)))

(defn add-call! [db {:keys [args] :as call}]
  (let [id (util/new-id "c")]
    (db/insert! db :tool_calls (assoc call :id id :status "requested" :args (util/to-json args)
                                      :created-at (util/now)))
    (tool-call db id)))

(defn add-reply!
  "Record a model reply together with the calls it requests. Returns those calls."
  [db session-id turn-id text calls]
  (db/with-tx db
    (let [{:keys [id]} (db/query-one db "INSERT INTO messages(session_id, turn_id, role, content, created_at)
                                         VALUES (?, ?, 'assistant', ?, ?) RETURNING id"
                                     session-id turn-id text (util/now))]
      (db/exec! db "UPDATE sessions SET updated_at = ? WHERE id = ?" (util/now) session-id)
      (vec (map-indexed (fn [i {:keys [name args]}]
                          (add-call! db {:session-id session-id :turn-id turn-id :message-id id
                                         :position i :name name :args args}))
                        calls)))))

(defn decide-call!
  "Record a decision on a call that is still open. Returns false when it was already settled."
  [db id status {:keys [risk reason by result]}]
  (= 1 (db/exec! db "UPDATE tool_calls SET status = ?, risk = coalesce(?, risk), reason = coalesce(?, reason),
                     decided_by = coalesce(?, decided_by), result = coalesce(?, result),
                     finished_at = CASE WHEN ? IN ('denied', 'error', 'done') THEN ? END
                     WHERE id = ? AND status IN ('requested', 'awaiting')"
                 status (some-> risk name) reason by result status (util/now) id)))

(defn claim-call!
  "Move an approved call to running. Only one caller can succeed, so a call runs at most once."
  [db id]
  (= 1 (db/exec! db "UPDATE tool_calls SET status = 'running', started_at = ?
                     WHERE id = ? AND status = 'approved'" (util/now) id)))

(defn finish-call! [db id status result]
  (db/exec! db "UPDATE tool_calls SET status = ?, result = ?, finished_at = ?
                WHERE id = ? AND status = 'running'" status result (util/now) id))

(defn claim-task!
  "True when a periodic task is due. Then no other process gets it until the next time. The first
  call only starts the clock."
  [db task interval-ms]
  (db/with-tx db
    (let [now (util/now)]
      (if (db/query-one db "SELECT 1 FROM maintenance WHERE task = ?" task)
        (pos? (db/exec! db "UPDATE maintenance SET started_at = ?, finished_at = NULL WHERE task = ? AND started_at <= ?"
                        now task (- now interval-ms)))
        (do (db/insert! db :maintenance {:task task :started-at now}) false)))))

(defn postpone-task!
  "After a failure, make a task due again in a day instead of after its whole interval."
  [db task interval-ms]
  (db/exec! db "UPDATE maintenance SET started_at = ? WHERE task = ?" (+ (- (util/now) interval-ms) (* 24 60 60 1000)) task))

(defn finish-task! [db task note]
  (db/exec! db "UPDATE maintenance SET finished_at = ?, note = ? WHERE task = ?" (util/now) note task))

(defn- waiting [db condition]
  (map parse-call
       (db/query db (str "SELECT c.*, s.title AS session_title FROM tool_calls c JOIN sessions s ON s.id = c.session_id
                          JOIN turns t ON t.id = c.turn_id
                          WHERE c.status = 'awaiting' AND t.status = 'awaiting' AND c.name " condition " 'ask_user' ORDER BY c.created_at"))))

(defn awaiting-calls [db] (waiting db "<>"))
(defn awaiting-questions [db] (waiting db "="))
