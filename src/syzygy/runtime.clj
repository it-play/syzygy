(ns syzygy.runtime
  "Puts the database, configuration, tools and providers together into the ctx of the agent loop."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.cleanup :as cleanup]
            [syzygy.db :as db]
            [syzygy.delegate :as delegate]
            [syzygy.home :as home]
            [syzygy.mcp :as mcp]
            [syzygy.memory-tools :as memory-tools]
            [syzygy.model :as model]
            [syzygy.prompt :as prompt]
            [syzygy.provider :as provider]
            [syzygy.question :as question]
            [syzygy.schedule :as schedule]
            [syzygy.skill :as skill]
            [syzygy.skill-tools :as skill-tools]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.tools :as tools]
            [syzygy.util :as util]
            [syzygy.web :as web]))

(def built-in-tools
  (concat tools/all web/all [question/tool] memory-tools/all skill-tools/all [delegate/tool] schedule/tools))

(defn- offered
  "A rule that denies a tool as a whole also hides it from the model."
  [{:keys [rules]} tools]
  (remove (fn [{:keys [name]}]
            (some #(and (= :deny (:action %)) (nil? (:match %)) (util/glob-match? (:tool %) name)) rules))
          tools))

(defn choose-provider
  "The named provider, or the default from config.edn."
  [config id]
  (let [id (or id (:provider config))]
    (when-not (contains? provider/providers id)
      (util/fail! (str "Choose a provider: " (str/join ", " (keys provider/providers))
                       (when-not id ". To set one up and make it the default, run: syzygy connect"))))
    id))

(defn unattended [_] {:decision :unattended})
(defn defer-all [_] {:decision :defer})

(defn open!
  "Returns a ctx with :warnings and a :close function. Stopping the JVM cancels running work, which
  also stops the processes it started."
  [{:keys [approve on-event]}]
  (let [config (home/config)
        db (db/open!)
        _ (store/recover! db)
        _ (store/prune-events! db (:event-retention-days config))
        _ (home/sweep-temp!)
        servers (mcp/connect-all! (:mcp config))
        root (cancel/token)
        background (atom [])
        stop #(do (cancel/cancel! root :shutdown) ((:close servers)))
        hook (Thread. ^Runnable stop)]
    (.addShutdownHook (Runtime/getRuntime) hook)
    {:db db :config config :complete model/complete! :cancel root
     :tools (tool/registry (offered config (concat built-in-tools (:tools servers))))
     :approve (or approve unattended) :on-event on-event
     :warnings (:warnings servers) :background background
     :close (fn []
              (stop)
              ;; They still have to record that they were cancelled.
              (doseq [work @background] (deref work 5000 nil))
              (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch IllegalStateException _))
              (db/close! db))}))

(defn upkeep!
  "Work that is due once in a while: deleting what is old and tidying memories. Returns what was
  done as text for the user. Problems must not disturb anything else."
  [ctx]
  (let [attempt #(try (%) (catch Exception _ nil))
        {:keys [deleted] :as cleaned} (attempt #(cleanup/run-if-due! ctx))]
    (concat (when (some pos? (vals deleted)) [(str "Deleted after " (get-in ctx [:config :cleanup :days]) " days without use: " (cleanup/summary cleaned))])
            (map #(str "Tidied memories. " (memory-tools/tidy-text %)) (attempt #(memory-tools/tidy! ctx))))))

(defn start-upkeep!
  "Do the upkeep in the background and pass each result to report."
  [{:keys [background] :as ctx} report]
  (swap! background conj (future (run! report (upkeep! ctx)))))

(def ^:private draft-request
  "Turn the work below into a reusable skill. Extract the general procedure: when it applies, the steps in order, the commands and tool calls that worked, what the user corrected, the pitfalls with their causes, and how to check the result. Leave out names, dates and anything that belongs only to this case. Add scripts only for steps that are purely mechanical. Then submit it with skill_propose exactly once. If there is no procedure worth repeating, do not submit anything and say why.")

(def ^:private revise-request
  "Improve the skill below using its recent outcomes. Fix what failed or was unclear and keep what works. Submit the complete new version under the same name with skill_propose exactly once. If nothing needs to change, do not submit anything and say why.")

(defn- draft-turn! [ctx provider workspace content]
  (when-not (model/tools? provider) (util/fail! (str provider " cannot use tools. Choose claude or codex.")))
  (let [id (store/create-session! (:db ctx) {:kind "review" :title "Skill draft" :provider provider :workspace workspace})]
    (assoc (agent/run-turn! (update ctx :tools select-keys ["skill_propose" "skill_view"]) id content)
           :session-id id)))

(defn draft-skill!
  "Ask the model to distil a session into a skill draft."
  [{:keys [db] :as ctx} provider session note]
  (let [transcript (str/join "\n\n" (prompt/blocks db session (store/messages db (:id session))
                                                   (store/calls-by-message db (:id session))))]
    (draft-turn! ctx provider (:workspace session)
                 (str draft-request (when note (str "\nThe user adds: " note))
                      "\n\nRecord of the work:\n" (util/truncate-middle transcript 60000)))))

(defn improve-skill! [{:keys [db] :as ctx} provider workspace name note]
  (let [{:keys [files version]} (skill/active db name)
        uses (skill/uses db name 20)]
    (draft-turn! ctx provider workspace
                 (str revise-request (when note (str "\nThe user adds: " note))
                      "\n\nSkill " name " v" version ":\n"
                      (str/join "\n\n" (for [[path text] files] (str "--- " path "\n" text)))
                      "\n\nRecent outcomes, newest first:\n"
                      (or (not-empty (str/join "\n" (for [{:keys [version action outcome session-id]} uses]
                                                      (str "v" version " " action ": " (or outcome "loaded") " (" session-id ")"))))
                          "none")))))
