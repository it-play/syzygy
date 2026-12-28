(ns syzygy.cli
  (:gen-class)
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.provider :as provider]
            [syzygy.util :as util])
  (:import [clojure.lang ExceptionInfo]
           [java.io IOException]))

(def usage
  (str "Syzygy | local agent harness\n\n"
       "  syzygy [provider]               Open a conversation (--resume ID continues one)\n"
       "  syzygy connect [provider]       Set up a provider: its official CLI, login and default\n"
       "  syzygy doctor [provider]        Check installation and login\n"
       "  syzygy login <provider>         Sign in using the official CLI\n"
       "  syzygy ask <provider> <prompt>  Send one request (- reads stdin)\n"
       "  syzygy verify [provider]        Test providers with real requests\n\n"
       "  syzygy run [provider] <prompt>  Run one task with tools (--session ID continues one)\n"
       "  syzygy session <action>         List, show, cancel, keep or delete sessions\n"
       "  syzygy worktree <action>        List or remove separate checkouts\n"
       "  syzygy cleanup [action]         Delete what is old now, or change when that happens\n"
       "  syzygy memory <action>          List, search, add, edit, tidy or delete memories\n"
       "  syzygy skill <action>           Review, approve, draft or roll back skills\n"
       "  syzygy tools                    List the tools that the agent can use\n\n"
       "  syzygy daemon <action>          Start, stop or check the background process, also at login\n"
       "  syzygy job <action>             Manage scheduled jobs\n"
       "  syzygy approvals                List calls and questions that wait for you\n"
       "  syzygy approve|deny <id>        Decide about a call\n"
       "  syzygy answer <id>              Answer a question\n"
       "  syzygy client <action>          Manage access for other clients\n"
       "  syzygy attach <session>         Follow a session through the daemon\n"
       "  syzygy version                  Show the installed version\n\n"
       "Providers: " (str/join ", " (keys provider/providers))))

(defn version
  "Written into the JAR by build.clj."
  []
  (if-let [file (io/resource "syzygy/version.txt")] (str/trim (slurp file)) "development"))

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
    "daemon" "client" "attach" "verify" "worktree" "cleanup" "tools" "answer"})

(defn- opens-chat? [cmd]
  (or (and (nil? cmd) (util/terminal?)) (contains? provider/providers cmd) (contains? #{"--resume" "--worktree"} cmd)))

(defn run [[cmd id & args :as all]]
  (cond
    (opens-chat? cmd) ((requiring-resolve 'syzygy.commands/run-command) "chat" all)

    (and (contains? #{nil "--help" "-h" "help"} cmd) (nil? id))
    (do (println usage) 0)

    (contains? agent-commands cmd)
    ((requiring-resolve 'syzygy.commands/run-command) cmd (if id (cons id args) args))

    (and (contains? #{"version" "--version"} cmd) (nil? id)) (do (println (version)) 0)

    (and (= cmd "connect") (empty? args) (or (nil? id) (contains? provider/providers id)))
    ((requiring-resolve 'syzygy.connect/connect!) id)

    (and (= cmd "doctor") (nil? id)) (doctor nil)
    (not (contains? #{"connect" "doctor" "login" "ask"} cmd)) (error! 2 usage)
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
