(ns syzygy.daemon
  "The optional background process. It runs due jobs, continues turns once their approvals are
  decided, and serves local clients."
  (:require [clojure.java.io :as io]
            [clojure.java.process :as process]
            [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.autostart :as autostart]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.invoke :as invoke]
            [syzygy.runtime :as runtime]
            [syzygy.schedule :as schedule]
            [syzygy.server :as server]
            [syzygy.store :as store]
            [syzygy.util :as util])
  (:import [java.io RandomAccessFile]
           [java.lang ProcessHandle]
           [java.util.concurrent Semaphore TimeUnit]))

(defn- log [& parts] (println (str (java.time.Instant/now)) (apply str parts)))

(defn- start-work!
  "Run f in the background if a worker is free. Returns false otherwise."
  [{:keys [^Semaphore workers]} f]
  (when (.tryAcquire workers)
    (Thread/startVirtualThread
     #(try (f) (catch Throwable t (log "error: " t)) (finally (.release workers))))
    true))

(defn- run-job! [{:keys [db] :as ctx} {:keys [id scheduled-for attempt job]}]
  (let [{:keys [provider workspace prompt zone] job-name :name} job]
    (log "run " id " of job " (:id job) " (" job-name "), attempt " attempt)
    (try
      (let [session-id (store/create-session! db {:kind "job" :title job-name :provider provider :workspace workspace})]
        (schedule/link-run! db id session-id)
        (let [result (invoke/run! ctx session-id (str prompt "\n\n(Scheduled for " (schedule/format-time scheduled-for zone) ")"))]
          (schedule/settle-run! db id result)
          (log "run " id " " (name (:status result)))))
      (catch Exception e
        (schedule/settle-run! db id {:status :error :error (or (ex-message e) (str e))})
        (log "run " id " failed: " (ex-message e))))))

(defn- resumable [db]
  (db/query db "SELECT t.session_id FROM turns t WHERE t.status = 'awaiting' AND NOT EXISTS (
                  SELECT 1 FROM tool_calls c WHERE c.turn_id = t.id AND c.status = 'awaiting')"))

(defn- settle-job-of! [db session-id result]
  (when-let [{:keys [id]} (db/query-one db "SELECT id FROM job_runs WHERE session_id = ? AND status = 'awaiting'" session-id)]
    (schedule/settle-run! db id result)))

(defn tick!
  "One round of work. Errors in one part must not stop the others."
  [{:keys [db config resuming] :as ctx}]
  (store/recover! db)
  (doseq [{:keys [session-id]} (resumable db)
          :when (not (contains? (first (swap-vals! resuming conj session-id)) session-id))]
    (when-not (start-work! ctx #(try
                                  (when-let [result (agent/resume-turn! ctx session-id)]
                                    (log "session " session-id " continued: " (name (:status result)))
                                    (settle-job-of! db session-id result))
                                  (finally (swap! resuming disj session-id))))
      (swap! resuming disj session-id)))
  ;; Turns that were cancelled while they waited for approval.
  (doseq [{:keys [id session-id]} (db/query db "SELECT r.id, r.session_id FROM job_runs r JOIN turns t ON t.id = r.turn_id
                                                WHERE r.status = 'awaiting' AND t.status = 'cancelled'")]
    (schedule/settle-run! db id {:status :cancelled :turn-id (:id (store/last-turn db session-id))}))
  (schedule/queue-due! db (util/now) (get-in config [:daemon :catch-up-ms]))
  (loop []
    (when (pos? (.availablePermits ^Semaphore (:workers ctx)))
      (when-let [run (schedule/claim-run! db (util/now))]
        (start-work! ctx #(run-job! ctx run))
        (recur)))))

(def ^:private upkeep-interval (* 10 60 1000))

(defn- keep-up!
  "Start the upkeep when nothing else is running. It decides itself whether anything is due."
  [{:keys [db ^Semaphore workers next-upkeep] :as ctx} capacity]
  (when (and (>= (util/now) @next-upkeep) (= capacity (.availablePermits workers))
             (nil? (db/query-one db "SELECT 1 FROM turns WHERE status = 'running'")))
    (reset! next-upkeep (+ (util/now) upkeep-interval))
    (start-work! ctx #(doseq [line (runtime/upkeep! ctx)] (log line)))))

(defn- lock-home!
  "Allow one daemon for each home directory. The lock ends with the process."
  []
  (let [file (RandomAccessFile. (io/file (home/dir) "daemon.lock") "rw")]
    (or (.tryLock (.getChannel file)) (util/fail! "The daemon is already running"))))

(defn info-file [] (home/path "daemon.json"))

(defn info
  "Address, token and pid of the running daemon, or nil."
  []
  (when (.isFile ^java.io.File (info-file))
    (let [{:strs [pid] :as info} (util/from-json (slurp (info-file)))
          handle (ProcessHandle/of pid)]
      (when (and (.isPresent handle) (.isAlive ^ProcessHandle (.get handle))) info))))

(defn- log-file [] (io/file (home/dir) "daemon.log"))

(defn- java-command
  "Runs Syzygy with the Java and the classpath of this process."
  [& args]
  (let [separator java.io.File/pathSeparator
        classpath (str/join separator (map #(.getAbsolutePath (io/file %))
                                           (str/split (System/getProperty "java.class.path") (re-pattern separator))))]
    (into [(str (io/file (System/getProperty "java.home") "bin" "java")) "--enable-native-access=ALL-UNNAMED"
           "-cp" classpath "clojure.main" "-m" "syzygy.cli"]
          args)))

(defn- sync-autostart! [config]
  ;; bin/syzygy names itself, so that a later change of dependencies does not break the next login.
  (let [args ["daemon" "run" "--at-login"]]
    (autostart/sync! config (if-let [launcher (System/getenv "SYZYGY_LAUNCHER")] (into [launcher] args) (apply java-command args))
                     (log-file))))

(defn autostart! [on?] (sync-autostart! (autostart/set! on?)))

(defn- serve! []
  (let [lock (lock-home!)
        {:keys [db config] :as ctx} (runtime/open! {:approve runtime/defer-all})
        workers (max 1 (get-in config [:daemon :workers]))
        ctx (assoc ctx :workers (Semaphore. workers) :resuming (atom #{}) :next-upkeep (atom 0))
        token (util/random-hex 32)
        {:keys [port stop]} (server/start! ctx {:port (get-in config [:daemon :port]) :owner-token token
                                                :start-work #(start-work! ctx %)})]
    (home/write-private! (info-file) (util/to-json {:pid (.pid (ProcessHandle/current)) :port port :token token}))
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(do (stop) (io/delete-file (info-file) true))))
    (doseq [warning (:warnings ctx)] (log "warning: " warning))
    (schedule/interrupt-runs! db)
    (log "started, pid " (.pid (ProcessHandle/current)) ", port " port)
    (loop []
      (try (tick! ctx) (keep-up! ctx workers) (catch Exception e (log "error: " e)))
      (Thread/sleep 1000)
      (recur))
    lock))

(defn run-daemon!
  "Run in the foreground until the process is stopped."
  [& {:keys [at-login]}]
  (let [config (home/config)]
    (sync-autostart! config)
    (if (and at-login (not (get-in config [:daemon :autostart])))
      (do (log "not started: autostart is off in config.edn") 0)
      (serve!))))

(defn start!
  "Start the daemon in the background and wait until it answers."
  []
  (when (info) (util/fail! "The daemon is already running"))
  (let [log-file (log-file)
        ;; nohup keeps it alive when the terminal closes.
        ^Process child (apply process/start {:in (process/from-file "/dev/null")
                                             :out (process/to-file log-file :append true) :err :stdout
                                             :env (cond-> {} (System/getProperty "syzygy.home")
                                                          (assoc "SYZYGY_HOME" (str (home/root))))}
                              "nohup" (java-command "daemon" "run"))]
    (loop [tries 150]
      (cond
        (info) (info)
        (or (zero? tries) (not (.isAlive child))) (util/fail! (str "The daemon did not start. See " log-file))
        :else (do (Thread/sleep 200) (recur (dec tries)))))))

(defn stop! []
  (let [{:strs [pid]} (or (info) (util/fail! "The daemon is not running"))
        ^ProcessHandle handle (.get (ProcessHandle/of pid))]
    (.destroy handle)
    (try (.get (.onExit handle) 15 TimeUnit/SECONDS)
         (catch java.util.concurrent.TimeoutException _ (util/fail! "The daemon did not stop in time")))
    pid))
