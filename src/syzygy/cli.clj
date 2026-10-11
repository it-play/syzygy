(ns syzygy.cli
  (:gen-class)
  (:require [clojure.string :as str]
            [syzygy.provider :as provider])
  (:import [clojure.lang ExceptionInfo]
           [java.io IOException]))

(def usage
  (str "Syzygy | local agent harness\n\n"
       "  syzygy doctor [provider]        Check installation and login\n"
       "  syzygy login <provider>         Sign in using the official CLI\n"
       "  syzygy ask <provider> <prompt>  Send one request (- reads stdin)\n"
       "  syzygy verify [provider]        Test providers with real requests\n\n"
       "  syzygy chat [provider]          Start a conversation (--resume ID continues one)\n"
       "  syzygy run [provider] <prompt>  Run one task with tools (--session ID continues one)\n"
       "  syzygy session <action>         List, show, cancel or delete sessions\n"
       "  syzygy memory <action>          List, search, add, edit or delete memories\n"
       "  syzygy skill <action>           Review, approve, draft or roll back skills\n\n"
       "  syzygy daemon <action>          Start, stop or check the background process, also at login\n"
       "  syzygy job <action>             Manage scheduled jobs\n"
       "  syzygy approvals                List calls that wait for approval\n"
       "  syzygy approve|deny <id>        Decide one of them\n"
       "  syzygy client <action>          Manage access for other clients\n"
       "  syzygy attach <session>         Follow a session through the daemon\n\n"
       "Providers: " (str/join ", " (keys provider/providers))))

(defn- error! [code message]
  (binding [*out* *err*] (println message))
  code)

(defn- doctor [id]
  (let [ids (if id [id] (keys provider/providers))
        results (mapv provider/inspect ids)]
    (doseq [[provider-id {:keys [state version message]}] (map vector ids results)]
      (println (format "%-8s  %-9s  %-10s  %s" provider-id (or version "-")
                       (str/upper-case (name state)) message)))
    (if (some #(= :error (:state %)) results) 1 0)))

(defn- ask [id args]
  (let [prompt (if (= ["-"] args) (slurp *in*) (str/join " " args))]
    (if (str/blank? prompt)
      (error! 2 "Provide a prompt or use - to read from stdin.")
      (let [{:keys [exit out err]} (provider/ask! id prompt)]
        (if (zero? exit)
          (do (println (str/trim-newline out)) 0)
          (error! exit (if (str/blank? err)
                         (str id " exited with code " exit)
                         (str/trim-newline err))))))))

(def ^:private agent-commands
  #{"chat" "run" "session" "memory" "skill" "job" "approvals" "approve" "deny"
    "daemon" "client" "attach" "verify"})

(defn run [[cmd id & args]]
  (cond
    (and (contains? #{nil "--help" "-h" "help"} cmd) (nil? id))
    (do (println usage) 0)

    (contains? agent-commands cmd)
    ((requiring-resolve 'syzygy.commands/run-command) cmd (if id (cons id args) args))

    (and (= cmd "doctor") (nil? id)) (doctor nil)
    (not (contains? #{"doctor" "login" "ask"} cmd)) (error! 2 usage)
    (not (contains? provider/providers id))
    (error! 2 (str "Choose a provider: " (str/join ", " (keys provider/providers))))

    (= cmd "ask") (ask id args)
    (seq args) (error! 2 usage)
    (= cmd "doctor") (doctor id)
    (= cmd "login") (provider/login! id)))

(defn -main [& args]
  (System/exit
   (try
     (run args)
     (catch ExceptionInfo e
       (if (= :user (:type (ex-data e)))
         (error! (:exit (ex-data e) 1) (ex-message e))
         (throw e)))
     (catch IOException _
       (error! 1 "Could not run provider CLI. Check syzygy doctor.")))))
