(ns syzygy.cleanup-test
  "Worktrees and the deletion of what is old."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.cleanup :as cleanup]
            [syzygy.commands :as commands]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.memory :as memory]
            [syzygy.process :as process]
            [syzygy.sandbox :as sandbox]
            [syzygy.schedule :as schedule]
            [syzygy.skill :as skill]
            [syzygy.store :as store]
            [syzygy.support :as s]
            [syzygy.util :as util]
            [syzygy.worktree :as worktree]))

(use-fixtures :each s/temp-home)

(def ^:private day 86400000)

(defn- git [dir & args]
  (let [{:keys [exit out err]} (process/run! (into ["git" "-c" "user.name=t" "-c" "user.email=t@example.com"] args) {:dir (str dir) :env (into {} (System/getenv))})]
    (when-not (zero? exit) (throw (ex-info err {})))
    (str/trim out)))

(defn- repository! []
  (let [dir (s/workspace)]
    (git dir "init" "-q" "-b" "main")
    (.mkdirs (io/file dir "sub"))
    (spit (io/file dir "sub" "file") "one\n")
    (spit (io/file dir ".gitignore") "ignored\n")
    (git dir "add" "-A")
    (git dir "commit" "-q" "-m" "first")
    dir))

(defn- age! [db id days] (db/exec! db "UPDATE sessions SET updated_at = ? WHERE id = ?" (- (util/now) (* days day)) id))

(defn- worktree-of [{:keys [db] :as ctx} & [workspace]]
  (let [id (s/session! ctx)] [id (io/file (worktree/create! db id (or workspace (s/workspace)))) (worktree/of-session db id)]))

(deftest a-worktree-goes-only-when-nothing-is-lost
  (let [repository (repository!), ctx (s/ctx), {:keys [db]} ctx
        clean? #(and (= "main" (git repository "branch" "--format=%(refname:short)")) (= 1 (count (str/split-lines (git repository "worktree" "list"))))
                     (not (.exists (io/file repository ".git" "worktrees"))))]
    (let [[id dir found] (worktree-of ctx (io/file repository "sub"))]
      (is (= "sub" (.getName dir)))
      (is (= "one\n" (slurp (io/file dir "file"))))
      (is (= (str dir) (:workspace (store/session db id))))
      (is (= (home/repository repository) (home/repository dir)) "both share the memories of the project")
      (spit (io/file (:path found) "ignored") "x")
      (is (nil? (worktree/finish! db id)))
      (is (= (str (io/file repository "sub")) (:workspace (store/session db id))) "the session goes back")
      (is (not (.exists (home/worktrees))))
      (is (clean?)))
    (doseq [[label change! reason] [["a new file" #(spit (io/file % "new") "x") #"1 changed or new files"]
                                    ["a change" #(spit (io/file % "sub/file") "two") #"1 changed"]
                                    ["a commit" #(do (spit (io/file % "new") "x") (git % "add" "-A") (git % "commit" "-qm" "work")) #"1 commits that are not merged"]
                                    ["a commit without a branch" #(do (git % "checkout" "-q" "--detach") (git % "commit" "-q" "--allow-empty" "-m" "work")) #"1 commits"]
                                    ["a hidden change" #(do (git % "update-index" "--assume-unchanged" "sub/file") (spit (io/file % "sub/file") "two")) #"does not show"]
                                    ["a repository inside" #(git % "init" "-q" "ignored") #"another repository"]]]
      (testing label
        (let [[id dir found] (worktree-of ctx)]
          (change! dir)
          (is (re-find reason (worktree/finish! db id)))
          (is (.isDirectory dir))
          (is (re-find reason (cleanup/delete-session! db id)))
          (is (store/session db id) "the session stays with it")
          (is (nil? (worktree/remove! db found :force true)))
          (is (not (.exists dir)))
          (is (clean?)))))
    (testing "merged work can go"
      (let [[id dir found] (worktree-of ctx)]
        (git dir "commit" "-q" "--allow-empty" "-m" "work")
        (git repository "merge" "-q" (:branch found))
        (is (nil? (worktree/finish! db id)))
        (is (clean?))))
    (testing "a folder that the user deleted"
      (let [[id dir] (worktree-of ctx)]
        (home/delete-tree! dir)
        (is (nil? (worktree/finish! db id)))
        (is (clean?))))
    (testing "hooks and filters of the repository do not run"
      (let [hook (io/file repository ".git/hooks/post-checkout")]
        (io/make-parents hook)
        (spit hook "#!/bin/sh\ntouch \"$(git rev-parse --git-common-dir)/hooked\"\n")
        (.setExecutable hook true)
        (worktree/finish! db (first (worktree-of ctx)))
        (is (not (.exists (io/file repository ".git" "hooked"))))
        (git repository "config" "filter.x.smudge" "touch /tmp/x")
        (is (thrown-with-msg? Exception #"configures filter commands" (worktree-of ctx)))))
    (is (empty? (worktree/all db)))))

(deftest subagents-work-in-their-own-checkout
  (let [repository (repository!)
        ctx (s/ctx :config (assoc home/default-config :mode :auto)
                   :complete (fn [{:keys [blocks]}]
                               (let [text (str/join blocks)]
                                 (cond (str/includes? text "Task 1") (s/final text)
                                       (str/includes? text "status=done") (s/final "finished")
                                       (str/includes? text "change it") (s/calls "write_file" {"path" "sub/file" "content" "two\n"})
                                       (str/includes? text "only look") (s/calls "read_file" {"path" "sub/file"})
                                       :else (s/calls "delegate" {"tasks" [{"goal" "change it" "worktree" true} {"goal" "only look" "worktree" true}]})))))
        id (s/session! ctx), {:keys [text]} (s/turn! ctx id "go")
        [{:keys [path branch] :as left} & more] (worktree/all (:db ctx))]
    (is (nil? more) "the unused one is gone")
    (is (= "one\n" (slurp (io/file repository "sub/file"))))
    (is (= "two\n" (slurp (io/file path "sub/file"))))
    (is (str/includes? text (str "Worktree " path ", branch " branch ", has 1 changed or new files.\n M sub/file")))
    (testing "the parent may read it without asking, others may not"
      (let [assess (:assess (get (:tools ctx) "read_file")), args {"path" (str path "/sub/file")}, as #(assoc ctx :session (store/session (:db ctx) %))]
        (is (nil? (assess (as id) args)))
        (is (= "outside the workspace" (:ask (assess (as (s/session! ctx)) args))))))
    (testing "deleting the conversation waits for the work"
      (is (str/includes? (cleanup/delete-session! (:db ctx) id) path))
      (worktree/remove! (:db ctx) left :force true)
      (is (nil? (cleanup/delete-session! (:db ctx) id)))
      (is (empty? (db/query (:db ctx) "SELECT 1 FROM sessions WHERE id = ? OR parent_id IS NOT NULL" id))))))

(when (= :on (sandbox/state home/default-config))
  (deftest a-sandboxed-command-can-commit-in-a-worktree
    (let [repository (repository!), ctx (s/ctx), [_ dir] (worktree-of ctx)
          temp (io/file s/*root* "tmp")
          run (fn [command] (.mkdirs temp)
                (with-redefs [sandbox/temp-dirs (constantly [temp])]
                  (:exit (process/run! (sandbox/wrap home/default-config dir ["/bin/sh" "-c" command]) {:dir dir :env (into {} (System/getenv)) :timeout-ms 20000}))))]
      (is (zero? (run "echo x > new && git add new && git -c user.name=t -c user.email=t@t commit -qm x")))
      (doseq [command [(str "echo x > " repository "/sub/file") (str "echo x > " repository "/.git/config") (str "echo x > " repository "/.git/hooks/x")
                       "echo x > .git" "mkdir -p .agents/skills"]]
        (is (not (zero? (run command))) command)))))

(def ^:private marker "해바라기-7431")

(defn- traces
  "Files below the home directory that still contain the marker."
  []
  (for [file (file-seq (home/root)) :when (.isFile file)
        :when (str/includes? (String. (.readAllBytes (io/input-stream file)) "UTF-8") marker)]
    (.getName file)))

(deftest old-conversations-disappear-without-a-trace
  (repository!)
  (let [ctx (s/ctx :complete (fn [{:keys [blocks]}]
                               (if (str/includes? (str/join blocks) "Task 1") (s/final marker)
                                   (if (str/includes? (str/join blocks) "child") (s/final marker)
                                       (s/calls "delegate" {"tasks" [{"goal" (str "child " marker) "worktree" true}]} "ask_user" {"questions" [{"question" marker}]}
                                                "shell" {"command" (str "echo " marker)}))))
                   :approve (fn [{:keys [tool]}] (if (:question? tool) {:decision :answer :answers [{"status" "answered" "text" marker}]} {:decision :approve :scope :session})))
        {:keys [db]} ctx
        old (s/session! ctx), pinned (s/session! ctx), recent (s/session! ctx), waiting (s/session! ctx)
        job (schedule/create! db {:prompt "x" :schedule "every 1h" :provider "claude" :workspace "/"})
        config (:config ctx)]
    (s/turn! ctx old marker)
    (skill/draft! db {"SKILL.md" (str "---\nname: x\ndescription: d\n---\n\n" marker)} {:session-id old})
    (skill/reject! db "x" 1)
    (db/exec! db "UPDATE skill_versions SET decided_at = 1")
    (skill/record-use! db {:name "x" :version 1} old "run" marker)
    (let [first-id (memory/save! db config {:kind "preference" :content (str "likes " marker) :workspace "/" :session-id old :author "agent"})]
      (memory/save! db config {:kind "preference" :content "Likes flowers" :replaces [first-id] :workspace "/" :session-id old :author "agent"}))
    (db/exec! db "UPDATE memory_archive SET archived_at = 1")
    (db/insert! db :job_runs {:id "r1" :job-id job :scheduled-for 1 :status "done" :session-id old :result marker :run-at 1 :finished-at 1})
    (spit (home/path "daemon.log") (str "2020-01-01T00:00:00Z run " marker "\nat trace\n" (java.time.Instant/now) " recent\n"))
    (doseq [id [pinned recent]] (s/turn! (assoc ctx :complete (constantly (s/final "ok"))) id "hello"))
    (s/turn! (assoc ctx :approve (constantly {:decision :defer}) :complete (constantly (s/calls "shell" {"command" "true"}))) waiting "hello")
    (db/exec! db "UPDATE sessions SET pinned = 1 WHERE id = ?" pinned)
    (doseq [id [old pinned waiting]] (age! db id 31))
    (age! db recent 29)
    (is (seq (traces)))
    (testing "a preview changes nothing"
      (is (= 1 (get-in (cleanup/run! ctx :preview true) [:deleted "sessions"])))
      (is (store/session db old)))
    (is (= [old] (map :id (cleanup/expiring db config 0))))
    (is (= 2 (count (cleanup/expiring db config 1))))
    (let [{:keys [deleted kept]} (cleanup/run! ctx)]
      (is (= {"sessions" 1 "worktrees" 0 "job runs" 1 "finished jobs" 0 "replaced memories" 1 "rejected skill drafts" 1} deleted))
      (is (empty? kept)))
    (is (= #{pinned recent waiting} (set (map :id (db/query db "SELECT id FROM sessions")))))
    (is (= [] (traces)))
    (is (= [["Likes flowers" nil]] (map (juxt :content :source-session) (memory/all db))))
    (is (= [{:n 0}] (db/query db "SELECT count(*) AS n FROM pragma_foreign_key_check")))
    (is (not (.exists (home/path "skills" "x"))))
    (is (re-matches #"\S+ recent\n" (slurp (home/path "daemon.log"))))
    (is (= 1 (count (schedule/jobs db))) "an active job stays")))

(deftest files-of-the-user-are-not-swept
  (let [ctx (s/ctx), file #(apply io/file (home/path "skills") %&)
        elsewhere (io/file s/*root* "elsewhere")
        put! (fn [f] (io/make-parents f) (spit f "x") (doseq [f [f (.getParentFile f)]] (.setLastModified f 1000)) f)
        mine [(put! (file "own" "SKILL.md")) (put! (file "own" "scripts" "a.clj")) (put! (file "note.txt")) (put! (io/file elsewhere "1" "SKILL.md"))]
        left (put! (file "gone" "2" "SKILL.md")), new-draft (file "fresh" "1" "SKILL.md")]
    (io/make-parents new-draft)
    (spit new-draft "x")
    (java.nio.file.Files/createSymbolicLink (.toPath (file "linked")) (.toPath elsewhere) (make-array java.nio.file.attribute.FileAttribute 0))
    (cleanup/run! ctx)
    (is (every? #(.exists %) (conj mine new-draft (file "linked"))))
    (is (not (.exists left)))
    (is (not (.exists (file "gone"))) "an empty folder goes with its last version")))

(deftest deleting-one-session-by-hand-leaves-no-trace
  (let [ctx (s/ctx), id (s/session! ctx)]
    (s/turn! ctx id marker)
    (is (seq (traces)))
    (binding [*out* (java.io.StringWriter.)] (commands/run-command "session" ["delete" id]))
    (is (= [] (traces)))))

(deftest work-in-an-old-worktree-is-kept-and-reported
  (let [repository (repository!), ctx (s/ctx), {:keys [db]} ctx
        [busy dir] (worktree-of ctx), [idle idle-dir] (worktree-of ctx), [_ lost-dir lost] (worktree-of ctx)]
    (spit (io/file dir "new") "work")
    (doseq [id [busy idle]] (age! db id 40))
    (db/exec! db "DELETE FROM sessions WHERE id = ?" (:session-id lost))
    (is (= 1 (count (:kept (cleanup/run! ctx :preview true)))))
    (let [{:keys [deleted kept]} (cleanup/run! ctx)]
      (is (= [1 2] ((juxt #(get % "sessions") #(get % "worktrees")) deleted)))
      (is (= 1 (count kept)))
      (is (re-find #"1 changed or new files" (first kept))))
    (is (= [true false false] (map #(.exists %) [dir idle-dir lost-dir])))
    (is (= [busy] (map :id (db/query db "SELECT id FROM sessions"))))))

(deftest an-older-database-is-upgraded
  (let [file (str (io/file s/*root* "old.db"))
        old (with-redefs [db/migrations (vec (take 1 @#'db/migrations))] (db/open! file))]
    (db/exec! old "INSERT INTO sessions(id, kind, provider, workspace, boundary, created_at, updated_at) VALUES ('s_1', 'chat', 'claude', '/', 'b', 1, 1)")
    (db/close! old)
    (let [db (db/open! file)]
      (is (= 0 (:pinned (store/session db "s_1"))))
      (is (nil? (cleanup/delete-session! db "s_1")))
      (db/close! db))))

(deftest cleanup-runs-once-a-day-and-can-be-turned-off
  (let [ctx (s/ctx), {:keys [db]} ctx, id (s/session! ctx), due! #(db/exec! db "UPDATE maintenance SET started_at = 0")]
    (age! db id 31)
    (is (nil? (cleanup/run-if-due! ctx)) "the first time only starts the clock")
    (due!)
    (is (nil? (cleanup/run-if-due! (assoc-in ctx [:config :cleanup :enabled] false))))
    (is (= 0 (get-in (cleanup/run-if-due! (assoc-in ctx [:config :cleanup :days] 60)) [:deleted "sessions"])))
    (is (nil? (cleanup/run-if-due! ctx)) "not twice on one day")
    (due!)
    (is (= 1 (get-in (cleanup/run-if-due! ctx) [:deleted "sessions"])))))
