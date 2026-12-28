(ns syzygy.chat
  "The interactive terminal session."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.cleanup :as cleanup]
            [syzygy.compact :as compact]
            [syzygy.connect :as connect]
            [syzygy.discover :as discover]
            [syzygy.invoke :as invoke]
            [syzygy.memory :as memory]
            [syzygy.provider :as provider]
            [syzygy.question :as question]
            [syzygy.render :refer [printer say]]
            [syzygy.runtime :as runtime]
            [syzygy.store :as store]
            [syzygy.util :as util]
            [syzygy.worktree :as worktree]))

(defn- ask-line [prompt]
  (binding [*out* *err*] (print prompt) (flush))
  (read-line))

(defn call-text
  "Everything that a call would do, for whoever has to approve it."
  [{:keys [name args]}]
  (util/truncate-middle (if (= "shell" name) (str (get args "command") (when-let [more (seq (dissoc args "command"))]
                                                                         (str "\n" (str/join "\n" (for [[k v] more] (str k ": " (util/to-json v)))))))
                            (str/join "\n" (for [[k v] args] (str k ": " (if (string? v) v (util/to-json v))))))
                        3000))

(defn decision
  "Read a typed answer to an approval."
  [text grantable?]
  (case (str/lower-case text)
    ("y" "yes") {:decision :approve}
    "s" (if grantable? {:decision :approve :scope :session} {:decision :deny})
    ("n" "no" "") {:decision :deny}
    "q" {:decision :stop}
    {:decision :deny :reason text}))

(defn- ask-approval [{:keys [session call reason grantable?]}]
  (say "\n" (when (pos? (:depth session)) (str "Subagent " (:id session) ": "))
       (:name call) " needs approval: " reason)
  (say (str/replace (str "\n" (call-text call)) "\n" "\n    "))
  (let [answer (ask-line (str "[y] once" (when grantable? "  [s] rest of session")
                              "  [n] deny  [q] stop, or say what to do instead: "))]
    (if answer (decision (str/trim answer) grantable?) {:decision :stop})))

(defn approver
  "Ask on the terminal. Calls can come from several subagents at once, so one question at a time."
  []
  (let [lock (Object.)]
    (fn [{:keys [call tool] :as request}]
      (locking lock
        (if (:question? tool)
          (if-let [answers (question/ask-in-terminal (get-in call [:args "questions"]) say ask-line)]
            {:decision :answer :answers answers}
            {:decision :stop})
          (ask-approval request))))))

(def ^:private built-in
  [["/new" nil "start a new conversation"]
   ["/continue" nil "continue an interrupted turn"]
   ["/sessions" nil "list recent conversations"]
   ["/resume" "[ID]" "switch to another conversation"]
   ["/memory" nil "list saved memories"]
   ["/skills" nil "list skills and agents; each can be called with /NAME"]
   ["/compact" nil "shorten this conversation now"]
   ["/connect" "[PROVIDER]" "set up or switch the AI provider"]
   ["/help" nil "show this list"]
   ["/exit" nil "leave"]])

(defn- help [ui]
  (str (str/join "\n" (for [[command hint description] built-in] (format "%-21s %s" (str command (when hint (str " " hint))) description)))
       "\n\n" (:help ui)))

(defn- on-interrupt!
  "Make Ctrl-C run f. Returns a function that restores the previous behaviour."
  [f]
  (let [signal (sun.misc.Signal. "INT")
        previous (sun.misc.Signal/handle signal (reify sun.misc.SignalHandler (handle [_ _] (f))))]
    #(sun.misc.Signal/handle signal previous)))

(defn with-interrupt
  "Run f with a ctx that Ctrl-C cancels."
  [ctx f]
  (let [token (cancel/token (:cancel ctx))
        restore (on-interrupt! #(cancel/cancel! token :user))]
    (try (f (assoc ctx :cancel token)) (finally (restore) (cancel/release! token)))))

(defn- show-sessions [db]
  (doseq [{:keys [id title provider status]} (store/sessions db {:kinds ["chat"]})]
    (println (format "%s  %-8s  %-11s  %s" id provider (or status "-") (or title "")))))

(defn- show-commands [ctx workspace]
  (let [{:keys [warnings]} (discover/catalog ctx workspace), found (invoke/commands ctx workspace)]
    (println (if (seq found)
               (str/join "\n" (for [{:keys [command kind origin hint description]} found]
                                (format "%-24s  %-5s  %-7s  %s" (str command (when hint (str " " hint))) (name kind) (name origin)
                                        (util/one-line description 100))))
               "No skills or agents. They are read from .agents/skills and .agents/agents."))
    (doseq [warning warnings] (say "Warning: " warning))))

(defn- leave-worktree! [db session-id]
  (when session-id
    (when-let [left (worktree/finish! db session-id)]
      (say left "\nIt stays there. Remove it with: syzygy worktree remove " (:id (worktree/of-session db session-id)) " --force"))))

(def plain
  "The interface for a simple terminal: one line at a time. syzygy.tui offers the same functions."
  (merge connect/plain
         {:read #(ask-line "\n> ")
          :printer printer
          :interruptible with-interrupt
          :approve (approver)
          :greet (fn [provider] (say "Syzygy with " provider ". Type a message, or /help."))
          :help "Ctrl-C stops the current turn. Ctrl-D leaves."
          :describe (fn [_])
          :remember (fn [_])
          :transcript (fn [_])}))

(defn- pick-session
  "Returns the id of the conversation that the user chooses."
  [db ui]
  (let [found (store/sessions db {:kinds ["chat"]})]
    (when (empty? found) (util/fail! "There are no conversations yet."))
    (if-let [chosen ((:choose ui) "Which conversation?" (for [{:keys [title provider workspace]} found]
                                                          {:label (util/one-line (or title "untitled") 40) :description (str provider ", " (util/tilde workspace))}))]
      (:id (nth found chosen))
      (util/fail! "Nothing was chosen."))))

(defn run!
  "Hold a conversation until the user leaves. ui has the functions of plain."
  [{:keys [db config] :as ctx} {:keys [workspace session-id worktree ui] :or {ui plain} first-provider :provider}]
  (let [current (atom first-provider)
        create #(let [id (store/create-session! db {:provider @current :workspace workspace})]
                  (when worktree (say "Working in " (worktree/create! db id workspace)))
                  id)
        here #(if % (:workspace (store/session db %)) workspace)
        provider-of #(or (:provider (when % (store/session db %))) @current)
        notices (atom [])
        resume (fn [id]
                 (let [{:keys [title provider workspace] :as session} (store/find-session db id)]
                   (say "Resumed " (:id session) " (" provider "): " (or title "untitled") "\nIt works in " workspace)
                   ((:transcript ui) (->> (store/messages db (:id session))
                                          (filter #(and (contains? #{"user" "assistant"} (:role %)) (not (str/blank? (:content %))))) (take-last 6)))
                   (when (= "interrupted" (:status (store/last-turn db (:id session))))
                     (say "The last turn was interrupted. /continue picks it up; a new message drops it."))
                   (:id session)))
        turn (fn [id f]
               ((:interruptible ui) (assoc ctx :on-event ((:printer ui) id)) f))]
    ((:greet ui) (:name (provider/providers (or first-provider (provider-of (some->> session-id (store/find-session db) :id))))))
    ((:remember ui) (store/recent-inputs db 100))
    (doseq [warning (:warnings (discover/catalog ctx workspace))] (say "Warning: " warning))
    (when-let [soon (seq (cleanup/expiring db config 3))]
      (say (count soon) " conversations will be deleted within 3 days because nobody used them. See: syzygy session list"))
    (runtime/start-upkeep! ctx #(swap! notices conj %))
    (loop [id (some-> session-id resume)]
      (doseq [notice (first (reset-vals! notices []))] (say notice))
      ((:describe ui) {:provider (:name (provider/providers (provider-of id))) :workspace (here id)
                       :commands (lazy-cat (for [[command hint description] built-in] {:command command :hint hint :description description})
                                           (invoke/commands ctx (here id)))})
      (let [line ((:read ui))
            [command argument] (some-> line str/trim (str/split #"\s+" 2))]
        (if (or (nil? line) (contains? #{"/exit" "/quit"} command))
          (do (leave-worktree! db id)
              (when id (say "Continue this conversation with: syzygy --resume " id)))
          (recur
           (try
             (case command
               "" id
               "/help" (do (println (help ui)) id)
               "/new" (leave-worktree! db id)
               "/skills" (do (show-commands ctx (here id)) id)
               "/sessions" (do (show-sessions db) id)
               "/resume" (resume (or argument (pick-session db ui)))
               "/memory" (let [memories (memory/snapshot db config (here id))]
                           (println (or (not-empty (str/join "\n" (concat (map memory/usage-text (memory/usage config memories))
                                                                          (map memory/line memories))))
                                        "No memories"))
                           id)
               "/continue" (do (when-not (and id (turn id #(agent/resume-turn! % id))) (say "Nothing to continue.")) id)
               "/connect" (let [provider (connect/setup! (some-> argument str/lower-case) ui)]
                            (reset! current provider)
                            ;; A conversation stays with the provider that it began with.
                            (if (and id (not= provider (:provider (store/session db id))))
                              (do (say "This starts a new conversation. /sessions lists the previous one.") (leave-worktree! db id))
                              id))
               "/compact" (let [result (when id (turn id #(compact/compact! % (store/session db id) :force true)))]
                            (say (cond (nil? result) "Nothing to shorten."
                                       (:failed result) (str "Could not shorten it: " (:failed result))
                                       :else (str "Shortened to about " (:after result) " tokens.")))
                            id)
               (let [session (if id (store/session db id) {:workspace workspace :provider @current})
                     prepared (invoke/prepare ctx session line)]
                 ;; A path at the start of a message is not a command.
                 (if (and (invoke/command line) (nil? prepared))
                   (do (say "Unknown command. See /help and /skills.") id)
                   (let [id (or id (create))]
                     (turn id #(agent/run-turn! % id line prepared))
                     id))))
             (catch clojure.lang.ExceptionInfo e
               (when-not (= :user (:type (ex-data e))) (throw e))
               (say (ex-message e))
               id))))))
    0))
