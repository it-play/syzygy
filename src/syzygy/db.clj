(ns syzygy.db
  "SQLite access. One connection is shared under a lock; WAL lets other processes read and write."
  (:require [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [syzygy.home :as home]))

(defn query [{:keys [conn lock]} sql & params]
  (locking lock
    (jdbc/execute! conn (into [sql] params) {:builder-fn rs/as-unqualified-kebab-maps})))

(defn query-one [db sql & params] (first (apply query db sql params)))

(defn exec!
  "Run a statement and return the number of changed rows."
  [db sql & params]
  (or (:next.jdbc/update-count (first (apply query db sql params))) 0))

(defn transact! [{:keys [lock depth] :as db} f]
  (locking lock
    (if (pos? @depth)
      (f)
      (do
        (exec! db "BEGIN IMMEDIATE")
        (swap! depth inc)
        (try
          (let [result (f)]
            (exec! db "COMMIT")
            result)
          (catch Throwable t
            (try (exec! db "ROLLBACK") (catch Exception _))
            (throw t))
          (finally (swap! depth dec)))))))

(defmacro with-tx [db & body] `(transact! ~db (fn [] ~@body)))

(defn insert! [db table row]
  (let [columns (keys row)
        name-of #(.replace (name %) \- \_)]
    (apply exec! db
           (str "INSERT INTO " (name table)
                " (" (String/join ", " ^Iterable (map name-of columns)) ") VALUES ("
                (String/join ", " ^Iterable (repeat (count columns) "?")) ")")
           (vals row))))

(def ^:private migrations
  [["CREATE TABLE sessions (
       id TEXT PRIMARY KEY,
       kind TEXT NOT NULL,
       title TEXT,
       provider TEXT NOT NULL,
       workspace TEXT NOT NULL,
       parent_id TEXT REFERENCES sessions(id) ON DELETE CASCADE,
       depth INTEGER NOT NULL DEFAULT 0,
       boundary TEXT NOT NULL,
       prompt TEXT,
       prompt_meta TEXT,
       pruned_to INTEGER NOT NULL DEFAULT 0,
       tainted INTEGER NOT NULL DEFAULT 0,
       created_at INTEGER NOT NULL,
       updated_at INTEGER NOT NULL)"
    "CREATE INDEX sessions_updated ON sessions(updated_at)"
    "CREATE TABLE turns (
       id TEXT PRIMARY KEY,
       session_id TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
       status TEXT NOT NULL,
       steps INTEGER NOT NULL DEFAULT 0,
       error_type TEXT,
       error TEXT,
       owner_pid INTEGER,
       owner_started INTEGER,
       cancel_requested INTEGER NOT NULL DEFAULT 0,
       input_tokens INTEGER NOT NULL DEFAULT 0,
       cached_tokens INTEGER NOT NULL DEFAULT 0,
       output_tokens INTEGER NOT NULL DEFAULT 0,
       started_at INTEGER NOT NULL,
       finished_at INTEGER)"
    "CREATE UNIQUE INDEX one_active_turn ON turns(session_id) WHERE status IN ('running', 'awaiting')"
    "CREATE TABLE messages (
       id INTEGER PRIMARY KEY AUTOINCREMENT,
       session_id TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
       turn_id TEXT REFERENCES turns(id) ON DELETE CASCADE,
       role TEXT NOT NULL,
       content TEXT NOT NULL,
       meta TEXT,
       active INTEGER NOT NULL DEFAULT 1,
       created_at INTEGER NOT NULL)"
    "CREATE INDEX messages_session ON messages(session_id, id)"
    "CREATE TABLE tool_calls (
       id TEXT PRIMARY KEY,
       session_id TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
       turn_id TEXT NOT NULL REFERENCES turns(id) ON DELETE CASCADE,
       message_id INTEGER REFERENCES messages(id) ON DELETE CASCADE,
       parent_call TEXT REFERENCES tool_calls(id) ON DELETE CASCADE,
       position INTEGER NOT NULL DEFAULT 0,
       name TEXT NOT NULL,
       args TEXT NOT NULL,
       risk TEXT,
       status TEXT NOT NULL,
       reason TEXT,
       decided_by TEXT,
       result TEXT,
       created_at INTEGER NOT NULL,
       started_at INTEGER,
       finished_at INTEGER)"
    "CREATE INDEX tool_calls_message ON tool_calls(message_id, position)"
    "CREATE INDEX tool_calls_status ON tool_calls(status)"
    "CREATE TABLE grants (
       session_id TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
       subject TEXT NOT NULL,
       PRIMARY KEY (session_id, subject))"
    "CREATE TABLE events (
       seq INTEGER PRIMARY KEY AUTOINCREMENT,
       session_id TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE,
       turn_id TEXT,
       type TEXT NOT NULL,
       data TEXT NOT NULL,
       created_at INTEGER NOT NULL)"
    "CREATE INDEX events_session ON events(session_id, seq)"
    ;; The trigram tokenizer finds substrings, which Korean needs because particles attach to words.
    "CREATE VIRTUAL TABLE messages_fts USING fts5(
       content, content='messages', content_rowid='id', tokenize='trigram')"
    "CREATE TRIGGER messages_ai AFTER INSERT ON messages WHEN new.role IN ('user', 'assistant') BEGIN
       INSERT INTO messages_fts(rowid, content) VALUES (new.id, new.content); END"
    "CREATE TRIGGER messages_ad AFTER DELETE ON messages WHEN old.role IN ('user', 'assistant') BEGIN
       INSERT INTO messages_fts(messages_fts, rowid, content) VALUES ('delete', old.id, old.content); END"
    "CREATE TABLE memories (
       n INTEGER PRIMARY KEY AUTOINCREMENT,
       id TEXT NOT NULL UNIQUE,
       kind TEXT NOT NULL,
       project TEXT,
       content TEXT NOT NULL,
       author TEXT NOT NULL,
       source_session TEXT,
       source_message INTEGER,
       created_at INTEGER NOT NULL,
       updated_at INTEGER NOT NULL)"
    "CREATE VIRTUAL TABLE memories_fts USING fts5(
       content, content='memories', content_rowid='n', tokenize='trigram')"
    "CREATE TRIGGER memories_ai AFTER INSERT ON memories BEGIN
       INSERT INTO memories_fts(rowid, content) VALUES (new.n, new.content); END"
    "CREATE TRIGGER memories_ad AFTER DELETE ON memories BEGIN
       INSERT INTO memories_fts(memories_fts, rowid, content) VALUES ('delete', old.n, old.content); END"
    "CREATE TRIGGER memories_au AFTER UPDATE OF content ON memories BEGIN
       INSERT INTO memories_fts(memories_fts, rowid, content) VALUES ('delete', old.n, old.content);
       INSERT INTO memories_fts(rowid, content) VALUES (new.n, new.content); END"
    ;; Overwrite deleted entries in the index as well as in the table.
    "INSERT INTO messages_fts(messages_fts, rank) VALUES ('secure-delete', 1)"
    "INSERT INTO memories_fts(memories_fts, rank) VALUES ('secure-delete', 1)"
    "CREATE TABLE skill_versions (
       name TEXT NOT NULL,
       version INTEGER NOT NULL,
       status TEXT NOT NULL,
       digest TEXT NOT NULL,
       note TEXT,
       author TEXT NOT NULL,
       source_session TEXT,
       created_at INTEGER NOT NULL,
       decided_at INTEGER,
       PRIMARY KEY (name, version))"
    "CREATE UNIQUE INDEX one_active_version ON skill_versions(name) WHERE status = 'active'"
    "CREATE TABLE skill_uses (
       name TEXT NOT NULL,
       version INTEGER NOT NULL,
       session_id TEXT,
       action TEXT NOT NULL,
       outcome TEXT,
       created_at INTEGER NOT NULL)"
    "CREATE TABLE jobs (
       id TEXT PRIMARY KEY,
       name TEXT NOT NULL,
       prompt TEXT NOT NULL,
       provider TEXT NOT NULL,
       workspace TEXT NOT NULL,
       schedule TEXT NOT NULL,
       zone TEXT NOT NULL,
       status TEXT NOT NULL,
       max_retries INTEGER NOT NULL DEFAULT 0,
       next_run_at INTEGER,
       created_at INTEGER NOT NULL)"
    "CREATE TABLE job_runs (
       id TEXT PRIMARY KEY,
       job_id TEXT NOT NULL REFERENCES jobs(id) ON DELETE CASCADE,
       scheduled_for INTEGER NOT NULL,
       attempt INTEGER NOT NULL DEFAULT 1,
       status TEXT NOT NULL,
       skipped INTEGER NOT NULL DEFAULT 0,
       session_id TEXT REFERENCES sessions(id) ON DELETE SET NULL,
       turn_id TEXT,
       result TEXT,
       error TEXT,
       run_at INTEGER NOT NULL,
       started_at INTEGER,
       finished_at INTEGER,
       UNIQUE (job_id, scheduled_for, attempt))"
    "CREATE TABLE clients (
       id TEXT PRIMARY KEY,
       name TEXT NOT NULL,
       token_hash TEXT NOT NULL UNIQUE,
       scope TEXT NOT NULL,
       created_at INTEGER NOT NULL,
       last_seen_at INTEGER)"
    "CREATE TABLE provider_checks (
       provider TEXT NOT NULL,
       version TEXT,
       login TEXT,
       feature TEXT NOT NULL,
       ok INTEGER NOT NULL,
       error_type TEXT,
       duration_ms INTEGER,
       input_tokens INTEGER,
       output_tokens INTEGER,
       checked_at INTEGER NOT NULL)"]

   ["ALTER TABLE sessions ADD COLUMN agent TEXT"
    "ALTER TABLE sessions ADD COLUMN model TEXT"
    "ALTER TABLE sessions ADD COLUMN pinned INTEGER NOT NULL DEFAULT 0"
    "CREATE INDEX sessions_parent ON sessions(parent_id)"
    ;; What a model replaced or removed, so that the user can bring it back for a while.
    "CREATE TABLE memory_archive (
       id TEXT PRIMARY KEY,
       kind TEXT NOT NULL,
       project TEXT,
       content TEXT NOT NULL,
       author TEXT NOT NULL,
       source_session TEXT,
       created_at INTEGER NOT NULL,
       archived_at INTEGER NOT NULL,
       replaced_by TEXT)"
    ;; Not linked to sessions, because the files have to go before the row does.
    "CREATE TABLE worktrees (
       id TEXT PRIMARY KEY,
       session_id TEXT NOT NULL,
       repository TEXT NOT NULL,
       path TEXT NOT NULL,
       branch TEXT NOT NULL,
       base TEXT NOT NULL,
       origin TEXT NOT NULL,
       created_at INTEGER NOT NULL)"
    "CREATE TABLE maintenance (
       task TEXT PRIMARY KEY,
       started_at INTEGER NOT NULL,
       finished_at INTEGER,
       note TEXT)"]])

(defn- migrate! [db]
  (with-tx db
    (let [version (:user-version (query-one db "PRAGMA user_version"))]
      (when (> version (count migrations))
        (throw (ex-info "The database was created by a newer version of Syzygy" {:type :user})))
      (doseq [statements (drop version migrations), sql statements] (exec! db sql))
      (exec! db (str "PRAGMA user_version = " (count migrations))))))

(defn open!
  ([] (open! (str (home/dir) "/state.db")))
  ([file]
   (let [db {:conn (jdbc/get-connection (str "jdbc:sqlite:" file)) :lock (Object.) :depth (atom 0)}]
     (doseq [pragma ["busy_timeout = 10000" "journal_mode = WAL" "synchronous = FULL"
                     "foreign_keys = ON" "secure_delete = ON"]]
       (query db (str "PRAGMA " pragma)))
     (migrate! db)
     db)))

(defn close! [{:keys [conn lock]}]
  (locking lock (.close ^java.sql.Connection conn)))
