(ns syzygy.skill
  "Reviewed procedures. Each version is a directory with a SKILL.md and optional scripts:

    skills/NAME/VERSION/SKILL.md
    skills/NAME/VERSION/scripts/SCRIPT.clj

  Versions start as drafts. Only the user can activate one. The digest of the files is recorded at
  that point and checked on every use, so an edited skill has to be reviewed again."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.guard :as guard]
            [syzygy.home :as home]
            [syzygy.util :as util])
  (:import [java.io File]))

(def ^:private name-pattern #"[a-z0-9][a-z0-9-]{0,63}")
(def ^:private script-pattern #"[a-z0-9][a-z0-9_-]{0,63}\.clj")

(defn- ^File directory [name version] (home/path "skills" name (str version)))

(defn parse
  "Split SKILL.md into its header fields and body."
  [text]
  (let [[_ header body] (re-matches #"(?s)---\r?\n(.*?)\r?\n---\r?\n?(.*)" text)]
    (when-not header (util/fail! "SKILL.md must start with a header between two --- lines"))
    (let [fields (into {} (keep #(when-let [[_ k v] (re-matches #"([a-z-]+):\s*(.*?)\s*" %)] [k v]))
                       (str/split-lines header))]
      {:name (get fields "name")
       :description (get fields "description")
       :tools (set (re-seq #"[A-Za-z0-9_-]+" (get fields "tools" "")))
       :body (str/trim body)})))

(defn- check! [files]
  (let [{:keys [name description body] :as skill} (parse (get files "SKILL.md" ""))]
    (when-not (re-matches name-pattern (str name))
      (util/fail! "A skill name uses lowercase letters, digits and hyphens"))
    (when-not (<= 1 (count description) 300)
      (util/fail! "A skill needs a description of at most 300 characters"))
    (when (str/blank? body) (util/fail! "The skill has no instructions"))
    (when (> (reduce + (map count (vals files))) 100000)
      (util/fail! "A skill can have at most 100000 characters"))
    (doseq [path (keys (dissoc files "SKILL.md"))]
      (when-not (re-matches script-pattern (str/replace-first path "scripts/" ""))
        (util/fail! (str "Unexpected file in skill: " path))))
    skill))

(defn- read-files [^File dir]
  (into (sorted-map)
        (for [^File file (file-seq dir)
              :when (and (.isFile file) (not (.isHidden file)))]
          [(str/replace (str (.relativize (.toPath dir) (.toPath file))) "\\" "/") (slurp file)])))

(defn- digest [files] (util/sha256 (util/to-json (into (sorted-map) files))))

(defn versions [db name]
  (db/query db "SELECT * FROM skill_versions WHERE name = ? ORDER BY version" name))

(defn all [db] (db/query db "SELECT * FROM skill_versions ORDER BY name, version"))

(defn- version-row [db name version]
  (or (db/query-one db "SELECT * FROM skill_versions WHERE name = ? AND version = ?" name version)
      (util/fail! (str "No version " version " of skill " name))))

(defn files [db name version]
  (version-row db name version)
  (read-files (directory name version)))

(defn draft!
  "Save files as a new draft version. files maps SKILL.md and scripts/*.clj to their text."
  [db files {:keys [author note session-id]}]
  (let [{:keys [name]} (check! files)]
    (db/with-tx db
      (let [version (inc (or (:v (db/query-one db "SELECT max(version) AS v FROM skill_versions WHERE name = ?" name)) 0))
            dir (home/dir "skills" name (str version))]
        (doseq [[path text] files]
          (home/dir "skills" name (str version) (or (.getParent (io/file path)) "."))
          (home/write-private! (io/file dir path) text))
        (db/insert! db :skill_versions
                    {:name name :version version :status "draft" :digest (digest files) :note note
                     :author (or author "user") :source-session session-id :created-at (util/now)})
        {:name name :version version}))))

(defn import! [db path]
  (let [dir (io/file path)]
    (when-not (.isFile (io/file dir "SKILL.md")) (util/fail! (str "No SKILL.md in " path)))
    (draft! db (read-files dir) {:author "user" :note (str "Imported from " (.getCanonicalPath dir))})))

(defn warnings [files]
  (for [[path text] files, sign (guard/injection-signs text)] (str path ": " (name sign))))

(defn activate!
  "Approve a version, or return to an earlier one. The files on disk at this moment are what is approved."
  [db name version]
  (db/with-tx db
    (version-row db name version)
    (let [files (read-files (directory name version))]
      (when-not (= name (:name (check! files))) (util/fail! "The name in SKILL.md does not match"))
      (db/exec! db "UPDATE skill_versions SET status = 'retired' WHERE name = ? AND status = 'active'" name)
      (db/exec! db "UPDATE skill_versions SET status = 'active', digest = ?, decided_at = ? WHERE name = ? AND version = ?"
                (digest files) (util/now) name version))))

(defn reject! [db name version]
  (when (zero? (db/exec! db "UPDATE skill_versions SET status = 'rejected', decided_at = ?
                             WHERE name = ? AND version = ? AND status = 'draft'" (util/now) name version))
    (util/fail! (str "Version " version " of " name " is not a draft"))))

(defn disable! [db name]
  (when (zero? (db/exec! db "UPDATE skill_versions SET status = 'retired' WHERE name = ? AND status = 'active'" name))
    (util/fail! (str "Skill " name " is not active"))))

(defn- load-row [{:keys [name version] expected :digest}]
  (let [files (read-files (directory name version))]
    (when-not (= expected (digest files))
      (util/fail! (str "Skill " name " changed after it was approved. Review it with: syzygy skill show " name)))
    (assoc (parse (get files "SKILL.md")) :version version :files files)))

(defn active [db name]
  (if-let [row (db/query-one db "SELECT * FROM skill_versions WHERE name = ? AND status = 'active'" name)]
    (load-row row)
    (util/fail! (str "No active skill named " name))))

(defn index-text
  "One line for each active skill. The model loads the rest when it needs it."
  [db]
  (let [lines (for [row (db/query db "SELECT * FROM skill_versions WHERE status = 'active' ORDER BY name")
                    :let [{:keys [name description version]} (try (load-row row) (catch Exception _ nil))]
                    :when name]
                (str "- " name " (v" version "): " description))]
    (when (seq lines) (str "# Available skills\n" (str/join "\n" lines)))))

(defn record-use! [db {:keys [name version]} session-id action outcome]
  (db/insert! db :skill_uses {:name name :version version :session-id session-id :action action
                              :outcome (some-> outcome (util/one-line 500)) :created-at (util/now)}))

(defn uses [db name limit]
  (db/query db "SELECT * FROM skill_uses WHERE name = ? ORDER BY created_at DESC LIMIT ?" name limit))

(defn render
  "Build the files of a skill from structured fields."
  [{:strs [name description instructions tools scripts]}]
  (into {"SKILL.md" (str "---\nname: " name "\ndescription: " (util/one-line description 300)
                         (when (seq tools) (str "\ntools: " (str/join ", " tools)))
                         "\n---\n\n" (str/trim (str instructions)) "\n")}
        (for [{:strs [file code]} scripts] [(str "scripts/" file) code])))
