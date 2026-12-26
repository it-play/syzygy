(ns syzygy.worktree
  "Separate checkouts of a repository, so that work in one place does not disturb another. Each has
  its own branch and belongs to a session. They live next to the Syzygy home, not inside it, because
  tools may not touch Syzygy's own files.

  A worktree is only removed when that loses nothing: no changed or untracked files, no commits that
  exist nowhere else, and no other repository inside. Files that Git ignores do not count."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.util :as util])
  (:import [java.io File]
           [java.nio.file Files]))

(defn- git
  "Run Git without hooks or other programs that the repository may configure."
  [dir & args]
  (let [{:keys [exit out err]}
        (process/capture! (into ["git" "-c" "core.hooksPath=/dev/null" "-c" "core.fsmonitor=false"] args)
                          (assoc (provider/provider-env (System/getenv)) "GIT_OPTIONAL_LOCKS" "0" "LC_ALL" "C")
                          nil 120 {:dir (str dir)})]
    {:ok? (zero? exit) :out out :err (str/trim err)}))

(defn- git! [dir & args]
  (let [{:keys [ok? out err]} (apply git dir args)]
    (if ok? (str/trim out) (util/fail! (str "Git: " (util/one-line err 300))))))

(defn- own-commands
  "Filters that the repository itself configures. Checking out files would run them."
  [dir]
  (->> (str/split-lines (:out (git dir "config" "--local" "--get-regexp" "^filter\\..*\\.(smudge|clean|process)$")))
       (remove #(or (str/blank? %) (re-find #"^\S+ git-lfs " %)))
       seq))

(defn all [db] (db/query db "SELECT * FROM worktrees ORDER BY created_at"))

(defn of-session [db session-id] (db/query-one db "SELECT * FROM worktrees WHERE session_id = ?" session-id))

(defn of-children
  "Worktrees in which the subagents of a session worked."
  [db session-id]
  (db/query db "SELECT w.* FROM worktrees w JOIN sessions s ON s.id = w.session_id WHERE s.parent_id = ?" session-id))

(defn create!
  "Check out the current commit on a new branch and move the session there."
  [db session-id workspace]
  (let [top (home/project-root workspace)
        repository (home/repository workspace)
        _ (when-not (.exists (io/file top ".git")) (util/fail! (str workspace " is not in a Git repository")))
        _ (when (own-commands top) (util/fail! "This repository configures filter commands, which a checkout would run"))
        base (git! top "rev-parse" "--verify" "HEAD^{commit}")
        id (str/replace session-id #"^s_" "")
        branch (str "syzygy/" id)
        path (io/file (home/worktrees) (str (.getName repository) "-" id))
        inside (.relativize (.toPath top) (.toPath (.getCanonicalFile (io/file workspace))))
        target (.getCanonicalFile (io/file path (str inside)))]
    ;; The row comes first, so that a crash in between leaves nothing that is not on record.
    (db/insert! db :worktrees {:id id :session-id session-id :repository (str repository) :path (str path)
                               :branch branch :base base :origin (str workspace) :created-at (util/now)})
    (try
      (git! top "worktree" "add" "--quiet" "-b" branch (str path) base)
      (.mkdirs target)
      (catch Exception e
        (db/exec! db "DELETE FROM worktrees WHERE id = ?" id)
        (throw e)))
    (db/exec! db "UPDATE sessions SET workspace = ? WHERE id = ?" (str target) session-id)
    (str target)))

(defn- nested-repository?
  "True when a directory below the top holds a repository of its own, or when there is too much to look at."
  [^File top]
  (let [seen (volatile! 0)]
    (letfn [(search [^File dir]
              (some (fn [^File child]
                      (or (> (vswap! seen inc) 200000)
                          (and (= ".git" (.getName child)) (not= dir top))
                          (and (.isDirectory child) (not (Files/isSymbolicLink (.toPath child))) (search child))))
                    (.listFiles dir)))]
      (boolean (search top)))))

(defn unsaved
  "Why removing the worktree would lose work, or nil."
  [{:keys [repository path branch base]}]
  (let [dir (io/file path)
        commits (fn [from revision]
                  ;; Commits that no other branch, tag or remote contains.
                  (git from "rev-list" "--count" revision "--not" base (str "--exclude=" branch) "--branches" "--tags" "--remotes"))
        lost (fn [{:keys [ok? out err]}]
               (cond (not ok?) (str "Git cannot check it: " (util/one-line err 200))
                     (not= "0" (str/trim out)) (str (str/trim out) " commits that are not merged")))
        branch? (:ok? (git repository "show-ref" "--verify" "--quiet" (str "refs/heads/" branch)))]
    (cond
      (not (.isDirectory (io/file repository))) (when (.exists dir) "files, but its repository is gone")
      (not (.isDirectory dir)) (when branch? (lost (commits repository (str "refs/heads/" branch))))
      :else
      (let [status (git dir "status" "--porcelain" "--untracked-files=all" "--ignore-submodules=none")
            hidden (git dir "ls-files" "-v")]
        (cond
          (not (:ok? status)) (str "Git cannot check it: " (util/one-line (:err status) 200))
          (not (str/blank? (:out status))) (str (count (str/split-lines (str/trim-newline (:out status)))) " changed or new files")
          ;; Git was told to ignore changes to these files.
          (re-find #"(?m)^[a-zS] " (:out hidden)) "files whose changes Git does not show"
          (nested-repository? dir) "another repository or too many files inside it"
          :else (or (lost (commits dir "HEAD"))
                    (when branch? (lost (commits repository (str "refs/heads/" branch))))))))))

(defn remove!
  "Remove the files, the branch and the record. Returns nil, or why it was kept."
  [db {:keys [id repository path branch origin] :as worktree} & {:keys [force]}]
  (or (when-not force (unsaved worktree))
      (let [dir (io/file path), repository? (.isDirectory (io/file repository))]
        (when repository?
          (apply git repository (cond-> ["worktree" "remove"] force (conj "--force" "--force") true (conj path))))
        ;; Git leaves the folder when it no longer knows it. By now nothing in it is needed.
        (when (and (.exists dir) (or force (not repository?))) (home/delete-tree! dir))
        (if (.exists dir)
          "Git did not remove it"
          (do
            (when repository? (git repository "branch" "-D" "--quiet" branch))
            (.delete (.getParentFile dir))
            (db/with-tx db
              (db/exec! db "UPDATE sessions SET workspace = ? WHERE workspace = ? OR substr(workspace, 1, ?) = ?"
                        origin path (inc (count path)) (str path "/"))
              (db/exec! db "DELETE FROM worktrees WHERE id = ?" id))
            nil)))))

(defn finish!
  "Called when the work of a session is over. Removes an unused worktree and describes any other."
  [db session-id]
  (when-let [{:keys [path branch base] :as worktree} (of-session db session-id)]
    (when-let [reason (remove! db worktree)]
      (str "Worktree " path ", branch " branch ", has " reason "."
           (when-let [changes (not-empty (str (:out (git path "log" "--oneline" "--max-count=20" (str base "..HEAD")))
                                              (:out (git path "status" "--short" "--untracked-files=all"))))]
             (str "\n" (util/truncate-middle (str/trimr changes) 2000)))))))
