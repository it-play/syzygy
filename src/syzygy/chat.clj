(ns syzygy.chat
  "The interactive terminal session."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.compact :as compact]
            [syzygy.memory :as memory]
            [syzygy.render :refer [call-line printer say]]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(defn- ask-line [prompt]
  (binding [*out* *err*] (print prompt) (flush))
  (read-line))

(defn approver
  "Ask on the terminal. Calls can come from several subagents at once, so one question at a time."
  []
  (let [lock (Object.)]
    (fn [{:keys [session call tool reason grantable?]}]
      (locking lock
        (say "\n" (when (pos? (:depth session)) (str "Subagent " (:id session) ": "))
             (:name call) " needs approval: " reason)
        (say (str/replace (str "\n" (util/truncate-middle
                                     (if (= "shell" (:name call)) (tool/subject tool (:args call))
                                         (str/join "\n" (for [[k v] (:args call)]
                                                          (str k ": " (if (string? v) v (util/to-json v))))))
                                     3000))
                          "\n" "\n    "))
        (let [answer (ask-line (str "[y] once" (when grantable? "  [s] rest of session")
                                    "  [n] deny  [q] stop, or say what to do instead: "))
              text (str/trim (or answer ""))]
          (case (str/lower-case text)
            ("y" "yes") {:decision :approve}
            "s" (if grantable? {:decision :approve :scope :session} {:decision :deny})
            ("n" "no" "") {:decision (if answer :deny :stop)}
            "q" {:decision :stop}
            {:decision :deny :reason text}))))))

(def ^:private help
  "/new             start a new conversation
/continue        continue an interrupted turn
/sessions        list recent conversations
/resume ID       switch to another conversation
/memory          list saved memories
/compact         shorten this conversation now
/exit            leave (Ctrl-D also works)
Ctrl-C stops the current turn.")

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

(defn run! [{:keys [db] :as ctx} {:keys [provider workspace session-id]}]
  (let [create #(store/create-session! db {:provider provider :workspace workspace})
        resume (fn [id]
                 (let [{:keys [title provider] :as session} (store/find-session db id)]
                   (say "Resumed " (:id session) " (" provider "): " (or title "untitled"))
                   (when (= "interrupted" (:status (store/last-turn db (:id session))))
                     (say "The last turn was interrupted. /continue picks it up; a new message drops it."))
                   (:id session)))
        turn (fn [id f]
               (with-interrupt (assoc ctx :on-event (printer id)) f))]
    (say "Type a message, or /help.")
    (loop [id (some-> session-id resume)]
      (let [line (ask-line "\n> ")
            [command argument] (some-> line str/trim (str/split #"\s+" 2))]
        (when-not (or (nil? line) (contains? #{"/exit" "/quit"} command))
          (recur
           (try
             (case command
               "" id
               "/help" (do (println help) id)
               "/new" nil
               "/sessions" (do (show-sessions db) id)
               "/resume" (resume (or argument ""))
               "/memory" (do (println (or (not-empty (str/join "\n" (map memory/line (memory/all db)))) "No memories")) id)
               "/continue" (do (when-not (and id (turn id #(agent/resume-turn! % id))) (say "Nothing to continue.")) id)
               "/compact" (let [result (when id (compact/compact! ctx (store/session db id) :force true))]
                            (say (cond (nil? result) "Nothing to shorten."
                                       (:failed result) (str "Could not shorten it: " (:failed result))
                                       :else (str "Shortened to about " (:after result) " tokens.")))
                            id)
               (if (str/starts-with? command "/")
                 (do (say "Unknown command. See /help.") id)
                 (let [id (or id (create))]
                   (turn id #(agent/run-turn! % id line))
                   id)))
             (catch clojure.lang.ExceptionInfo e
               (when-not (= :user (:type (ex-data e))) (throw e))
               (say (ex-message e))
               id))))))
    0))
