(ns syzygy.discover
  "Finds the skills and agents that a session can use. Besides the skills that Syzygy manages itself
  it reads the folders that several tools share:

    .agents/skills/NAME/SKILL.md   the Agent Skills format, https://agentskills.io
    .agents/agents/NAME.md         a subagent: a header with its name and tools, then its instructions

  They are read from the workspace up to the root of the repository and then in the user's home. Of
  two with the same name the first one counts: Syzygy's own, the project's, the user's.

  Files of a project come with its repository, like AGENTS.md, and are used in the same way: they
  are checked for signs of prompt injection and can never widen what the approval rules allow."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.frontmatter :as frontmatter]
            [syzygy.guard :as guard]
            [syzygy.home :as home]
            [syzygy.skill :as skill]
            [syzygy.util :as util])
  (:import [java.io File]))

(def ^:private name-pattern #"[\p{L}\p{N}][\p{L}\p{N}_-]{0,63}")
(def ^:private max-size 200000)

(defn- folders [config workspace]
  (let [user (.getCanonicalFile (io/file (System/getProperty "user.home")))
        top (home/project-root workspace)
        parents (take-while some? (iterate #(when (not= % top) (.getParentFile ^File %)) (.getCanonicalFile (io/file workspace))))
        ;; A worktree lacks files that Git ignores, so the main working tree comes after it.
        project (remove #(= % user) (distinct (concat parents [(home/repository workspace)])))]
    (for [[origin dir] (concat (map #(vector :project %) project) [[:user user]])
          folder (:discover config)]
      {:origin origin :dir (io/file dir folder)})))

(defn- children [^File dir]
  (sort (remove #(or (.isHidden ^File %) (= "node_modules" (.getName ^File %))) (.listFiles dir))))

(defn- skill-files [^File dir depth]
  (when (pos? depth)
    (mapcat (fn [^File child]
              (let [file (io/file child "SKILL.md")]
                (cond (.isFile file) [file] (.isDirectory child) (skill-files child (dec depth)))))
            (children dir))))

(defn- agent-files [^File dir depth]
  (when (pos? depth)
    (mapcat (fn [^File child]
              (cond (.isDirectory child) (agent-files child (dec depth))
                    (str/ends-with? (.getName child) ".md") [child]))
            (children dir))))

(defn- read-definition [kind {:keys [origin ^File file]}]
  (when (> (.length file) max-size) (util/fail! "it is too large"))
  (let [content (slurp file)
        signs (when (= origin :project) (seq (guard/injection-signs content)))
        {:keys [fields body]} (frontmatter/parse content)
        text #(frontmatter/text fields %), words #(frontmatter/words fields %)
        from-path (if (= kind :skill) (.getName (.getParentFile file)) (str/replace (.getName file) #"\.md$" ""))
        id (str/lower-case (str/replace (or (text "name") from-path) #"\s+" "-"))]
    (when signs (util/fail! (str "it may contain a prompt injection (" (guard/describe signs) ")")))
    (when-not (re-matches name-pattern id) (util/fail! (str "the name " (pr-str id) " cannot be used")))
    (when-not (text "description") (util/fail! "it has no description"))
    (merge {:name id :kind kind :origin origin :file file :body body
            :description (util/one-line (text "description") skill/max-description)}
           (if (= kind :skill)
             {:dir (.getCanonicalFile (.getParentFile file))
              :model? (not= "true" (text "disable-model-invocation"))
              :user? (not= "false" (text "user-invocable"))
              :hint (text "argument-hint")}
             {:model? true :user? true :hint "TASK"
              :tools (words "tools") :without (words "disallowedTools") :skills (words "skills")
              :model (text "model") :max-steps (some-> (text "maxTurns") parse-long)
              :read-only? (= "plan" (text "permissionMode"))
              :worktree? (= "worktree" (text "isolation"))}))))

(defn- add-definition [kind found {:keys [^File file] :as source}]
  (try
    (let [{id :name :as definition} (read-definition kind source)]
      (if-let [other (get-in found [:entries id])]
        (update found :warnings conj (str file " is not used, because " (or (:file other) "a skill managed by Syzygy") " has the same name"))
        (assoc-in found [:entries id] definition)))
    (catch Exception e (update found :warnings conj (str file " was not loaded: " (util/one-line (ex-message e) 200))))))

(defn catalog
  "Returns {:skills :agents :warnings}. Skills and agents are maps from name to definition."
  [{:keys [db config]} workspace]
  (let [sources (vec (folders config workspace))
        find-all (fn [kind subfolder files initial]
                   (reduce #(add-definition kind %1 %2) {:entries initial :warnings []}
                           (for [{:keys [dir origin]} sources, file (take 500 (files (io/file dir subfolder) 4))]
                             {:origin origin :file file})))
        own (into (sorted-map) (for [found (skill/all-active db)]
                                 [(:name found) (assoc found :kind :skill :origin :syzygy :model? true :user? true)]))
        skills (find-all :skill "skills" skill-files own)
        agents (find-all :agent "agents" agent-files (sorted-map))]
    {:skills (:entries skills) :agents (:entries agents) :warnings (into (:warnings skills) (:warnings agents))}))

(defn skill [ctx workspace id]
  (or (get-in (catalog ctx workspace) [:skills id])
      ;; Explains, for example, that the skill changed after it was approved.
      (skill/active (:db ctx) id)))

;; What the model sees

(def ^:private index-size 8000)

(defn- index [title entries]
  (when (seq entries)
    (let [limit (max 60 (min 500 (quot index-size (count entries))))]
      (str title "\n" (str/join "\n" (for [{:keys [name description]} entries]
                                       (str "- " name ": " (util/one-line description limit))))))))

(defn skill-index [{:keys [skills]}] (index "# Available skills" (filter :model? (vals skills))))
(defn agent-index [{:keys [agents]}] (index "# Available agents" (vals agents)))

(defn- resources [^File dir]
  (letfn [(walk [^File d depth]
            (when (pos? depth) (mapcat #(if (.isDirectory ^File %) (walk % (dec depth)) [%]) (children d))))]
    (->> (walk dir 4)
         (map #(str (.relativize (.toPath dir) (.toPath ^File %))))
         (remove #{"SKILL.md"})
         (take 51))))

(defn skill-text
  "The instructions of a skill together with what belongs to it."
  [{:keys [name version body files tools dir origin]}]
  (if (= origin :syzygy)
    (let [scripts (keep #(second (re-matches #"scripts/(.*)" %)) (keys files))]
      (str "# " name " v" version "\n\n" body
           (when (seq scripts)
             (str "\n\nScripts (run with skill_run): " (str/join ", " scripts)
                  "\nTools they may call: " (if (seq tools) (str/join ", " (sort tools)) "none")))))
    (let [found (resources dir)]
      (str "# " name "\n\n" body
           "\n\nFolder of this skill: " dir ". Relative paths in it start there."
           (when (seq found)
             (str "\nIts files (read them with skill_view and file; run scripts with shell): "
                  (str/join ", " (take 50 found)) (when (> (count found) 50) ", ...")))))))

(defn skill-file
  "The text of a file that belongs to a skill."
  [{:keys [name files ^File dir origin]} path]
  (or (if (= origin :syzygy)
        (or (get files path) (get files (str "scripts/" path)))
        (let [file (.getCanonicalFile (File. dir ^String path))]
          (when (and (.startsWith (.toPath file) (.toPath dir)) (.isFile file))
            (when (> (.length file) 1000000) (util/fail! (str path " is too large")))
            (slurp file))))
      (util/fail! (str "No file " path " in the skill " name))))
