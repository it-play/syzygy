(ns syzygy.commands-test
  "The commands as a user runs them. Some tests start separate processes with a fake Claude Code."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.cli :as cli]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.memory :as memory]
            [syzygy.process :as process]
            [syzygy.store :as store]
            [syzygy.support :as s]
            [syzygy.worktree :as worktree])
  (:import [java.io StringWriter]
           [java.lang ProcessHandle]))

(use-fixtures :each s/temp-home)

(defn- invoke [& args]
  (binding [*out* (StringWriter.) *err* (StringWriter.)]
    {:exit (try (cli/run args) (catch clojure.lang.ExceptionInfo e (:exit (ex-data e) 1))) :out (str *out*) :err (str *err*)}))

(defn- id-in [{:keys [out]}] (re-find #"\b[a-z]_[0-9a-f]{12}\b" out))

(deftest memory-commands
  (let [id (id-in (invoke "memory" "add" "간결한" "답변을" "선호한다"))]
    (is (str/includes? (:out (invoke "memory" "list")) "간결한 답변을 선호한다"))
    (is (= 0 (:exit (invoke "memory" "edit" id "자세한 답변을 선호한다"))))
    (is (str/includes? (:out (invoke "memory" "search" "자세한")) id))
    (is (= 0 (:exit (invoke "memory" "delete" id))))
    (is (= "No memories\n" (:out (invoke "memory" "list"))))))

(deftest replaced-memories-can-be-listed-and-restored
  (let [old (id-in (invoke "memory" "add" "Likes tea"))
        db (db/open!)]
    (memory/save! db home/default-config {:kind "preference" :content "Likes coffee" :replaces [old] :workspace (s/workspace)})
    (is (re-find (re-pattern (str "Likes tea \\(" old ", replaced by m_")) (:out (invoke "memory" "history"))))
    (is (= 0 (:exit (invoke "memory" "restore" old))))
    (is (str/includes? (:out (invoke "memory" "list")) "Likes tea"))
    (is (= 1 (:exit (invoke "memory" "restore" old))) "only once")))

(deftest cleanup-commands
  (let [db (db/open!), id (s/session! {:db db}), old! #(db/exec! db "UPDATE sessions SET updated_at = 1")]
    (is (str/includes? (:out (invoke "cleanup" "off")) "off"))
    (is (str/includes? (:out (invoke "cleanup" "days" "14")) "off"))
    (is (str/includes? (:out (invoke "cleanup" "on")) "after 14 days"))
    (is (= {:enabled true :days 14} (:cleanup (home/config))))
    (doseq [args [["days" "0"] ["days" "x"] ["days"] ["later"] ["on" "now"]]]
      (is (not= 0 (:exit (apply invoke "cleanup" args))) (str args)))
    (old!)
    (is (= 0 (:exit (invoke "session" "keep" id))))
    (is (str/includes? (:out (invoke "cleanup")) "Deleted: nothing"))
    (is (= 0 (:exit (invoke "session" "unkeep" id))))
    (old!)
    (is (str/includes? (:out (invoke "cleanup" "preview")) "Would delete: 1 sessions"))
    (is (store/session db id))
    (is (str/includes? (:out (invoke "cleanup")) "Deleted: 1 sessions"))
    (is (nil? (store/session db id)))))

(deftest worktree-commands
  (let [dir (s/workspace), db (db/open!), id (s/session! {:db db})]
    (doseq [args [["init" "-q"] ["-c" "user.name=t" "-c" "user.email=t@example.com" "commit" "-q" "--allow-empty" "-m" "x"]]]
      (is (= 0 (:exit (process/run! (into ["git"] args) {:dir (str dir) :env (into {} (System/getenv))})))))
    (is (= "No worktrees\n" (:out (invoke "worktree" "list"))))
    (let [path (worktree/create! db id dir), short-id (:id (worktree/of-session db id))]
      (is (str/includes? (:out (invoke "worktree" "list")) "nothing to lose"))
      (spit (io/file path "new") "x")
      (is (str/includes? (:out (invoke "worktree" "list")) "1 changed or new files"))
      (is (= 1 (:exit (invoke "session" "delete" id))))
      (is (= 1 (:exit (invoke "worktree" "remove" short-id))))
      (is (.exists (io/file path)))
      (is (= 0 (:exit (invoke "worktree" "remove" short-id "--force"))))
      (is (not (.exists (io/file path))))
      (is (= 0 (:exit (invoke "session" "delete" id)))))))

(deftest tools-are-listed-with-what-happens-to-them
  (let [out (:out (invoke "tools"))]
    (is (re-find #"(?s)Web\n  web_fetch +runs .*  web_search +runs " out))
    (is (re-find #"shell +needs approval" out)))
  (spit (io/file (home/dir) "config.edn") (pr-str {:mode :read-only :rules [{:tool "web_*" :action :deny}]}))
  (let [out (:out (invoke "tools"))]
    (is (not (str/includes? out "web_")))
    (is (re-find #"write_file +is refused" out))))

(deftest skill-commands
  (let [dir (io/file s/*root* "report")
        write! (fn [body] (.mkdirs dir)
                 (spit (io/file dir "SKILL.md") (str "---\nname: report\ndescription: Use for reports\n---\n\n" body "\n")))]
    (write! "First")
    (is (str/includes? (:out (invoke "skill" "import" (str dir))) "Draft report v1"))
    (is (re-find #"report +v1 +draft" (:out (invoke "skill" "list"))))
    (is (= 0 (:exit (invoke "skill" "approve" "report" "1"))))
    (write! "Second")
    (invoke "skill" "import" (str dir))
    (invoke "skill" "approve" "report" "2")
    (is (str/includes? (:out (invoke "skill" "rollback" "report")) "back at v1"))
    (is (re-find #"v1 +active" (:out (invoke "skill" "list"))))
    (is (= 1 (:exit (invoke "skill" "rollback" "report"))) "nothing earlier is left")))

(deftest job-commands
  (let [added (invoke "job" "add" "claude" "--schedule" "0 9 * * mon-fri" "--zone" "Asia/Seoul" "--name" "아침 보고" "할 일을 정리해")
        id (id-in added)]
    (is (= 0 (:exit added)))
    (is (str/includes? (:err added) "daemon start"))
    (is (str/includes? (:out (invoke "job" "list")) "아침 보고"))
    (is (= "No runs\n" (:out (invoke "job" "runs" id))))
    (is (= [0 0 0] (map #(:exit (invoke "job" % id)) ["pause" "resume" "cancel"])))))

(deftest mistakes-have-an-exit-code
  (doseq [args [["session"] ["session" "show"] ["memory" "nope"] ["skill" "approve" "x"] ["job" "add" "claude" "text"]
                ["run"] ["run" "claude" "--nope" "x"] ["approve"] ["client" "add"] ["chat" "claude" "extra"] ["daemon"]]]
    (is (= 2 (:exit (apply invoke args))) (str/join " " args)))
  (doseq [args [["session" "show" "s_missing"] ["memory" "delete" "m_missing"] ["daemon" "status"] ["attach" "s_missing"]
                ["approve" "c_missing"] ["memory" "add" "password: hunter2hunter2"]]]
    (is (= 1 (:exit (apply invoke args))) (str/join " " args))))

;; Separate processes

(def ^:private fake-claude
  "#!/bin/sh
case \"$*\" in
  *--version*) echo '2.0.0 (fake)'; exit 0;;
  *'auth status'*) echo '{\"loggedIn\":true,\"authMethod\":\"claude.ai\"}'; exit 0;;
esac
case \"$(cat)\" in
  *'status=unknown'*) reply='{\"kind\":\"final\",\"text\":\"it was cut off\",\"calls\":[]}';;
  *'status=done'*) reply='{\"kind\":\"final\",\"text\":\"it ran\",\"calls\":[]}';;
  *) reply='{\"kind\":\"tool_calls\",\"text\":\"\",\"calls\":[{\"name\":\"shell\",\"arguments\":\"{\\\"command\\\":\\\"echo x >> ran; sleep SECONDS\\\"}\"}]}';;
esac
echo \"{\\\"type\\\":\\\"result\\\",\\\"subtype\\\":\\\"success\\\",\\\"is_error\\\":false,\\\"structured_output\\\":$reply,\\\"usage\\\":{}}\"
")

(defn- setup! [seconds rules]
  (let [script (io/file s/*root* "claude")]
    (spit script (str/replace fake-claude "SECONDS" (str seconds)))
    (.setExecutable script true)
    (spit (io/file (home/dir) "config.edn") (pr-str (assoc s/rules-only :rules rules)))))

(defn- syzygy
  "Run a command in its own JVM."
  [args & [input]]
  (process/run! (into [(str (io/file (System/getProperty "java.home") "bin" "java")) "--enable-native-access=ALL-UNNAMED"
                       "-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "syzygy.cli"] args)
                {:env (assoc (into {} (System/getenv)) "SYZYGY_HOME" (str (home/root)) "SYZYGY_CWD" (str (s/workspace))
                             "SYZYGY_CLAUDE_BIN" (str (io/file s/*root* "claude")))
                 :input input :timeout-ms 40000}))

(defn- ran [] (let [file (io/file (s/workspace) "ran")] (if (.exists file) (slurp file) "")))

(deftest a-task-runs-in-the-directory-of-the-user
  (setup! 0 [{:tool "shell" :action :allow}])
  (let [{:keys [exit out err]} (syzygy ["run" "claude" "-"] "여러\n줄")]
    (is (= [0 "it ran" "x\n"] [exit (str/trim out) (ran)]) err)))

(deftest without-a-terminal-nothing-is-approved
  (setup! 0 [])
  (let [{:keys [err]} (syzygy ["run" "claude" "go"] "y\ny\n")]
    (is (str/includes? err "nobody is available"))
    (is (= "" (ran)))))

(deftest a-killed-process-leaves-a-session-that-can-continue
  (setup! 20 [{:tool "shell" :action :allow}])
  (let [db (db/open!)
        process (future (syzygy ["run" "claude" "go"]))
        turn #(db/query-one db "SELECT * FROM turns")]
    (is (s/wait-until #(= "x\n" (ran))))
    (.destroyForcibly ^ProcessHandle (.get (ProcessHandle/of (:owner-pid (turn)))))
    (is (not= 0 (:exit @process)))
    (let [id (:session-id (turn))]
      (is (= "interrupted" (do (store/recover! db) (:status (turn)))))
      (let [{:keys [out err]} (syzygy ["chat" "--resume" id] "/continue\n/exit\n")]
        (is (str/includes? out "it was cut off") err))
      (testing "the command that was running is not run again"
        (is (= "x\n" (ran)))
        (is (= ["unknown"] (map :status (s/all-calls {:db db}))))))))
