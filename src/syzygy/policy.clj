(ns syzygy.policy
  "Decide whether a tool call runs, needs approval or is refused.

  1. A refusal by the tool itself or by read-only mode always stands.
  2. Of the matching rules in config.edn the strictest wins: deny, then ask, then allow.
  3. A tool can require approval for a protected target. Only an allow rule with :match lifts it,
     and nothing does for a command that leaves the sandbox.
  4. Approval given earlier for the rest of the session applies.
  5. A tool can ask to confirm a target that it would otherwise use freely.
  6. Otherwise the mode and the risk of the tool decide."
  (:require [clojure.string :as str]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(def ^:private shell-syntax #"[;&|<>`\n\r]|\$[({]")

(defn- rule-matches? [{:keys [match action] pattern :tool} {:keys [name]} subject]
  (and (util/glob-match? pattern name)
       (or (nil? match)
           (if (= name "shell")
             (if (= action :allow)
               ;; "git status*" must not allow "git status; rm -rf .".
               (and (not (re-find shell-syntax subject)) (util/glob-match? match subject))
               (some #(util/glob-match? match (str/trim %))
                     (cons subject (str/split subject #"[;&|`\n\r]+|\$\("))))
             (util/glob-match? match subject)))))

(defn- default-action [mode risk tainted?]
  (case risk
    :read [:allow nil]
    :state (cond
             (= mode :read-only) [:deny "changes are disabled in read-only mode"]
             tainted? [:ask "the session has read outside content, which could be steering this change"]
             :else [:allow nil])
    :write (case mode
             :read-only [:deny "changes are disabled in read-only mode"]
             :auto [:allow nil]
             [:ask "changes files"])
    (if (= mode :read-only)
      [:deny "commands are disabled in read-only mode"]
      [:ask (case risk
              :exec "runs a command"
              :external "uses an outside service"
              "makes a lasting change")])))

(defn usual
  "What normally happens to a tool of this kind, for lists."
  [{:keys [mode]} risk]
  (case (first (default-action mode risk false)) :allow "runs" :ask "needs approval" :deny "is refused"))

(defn grant-subject [{:keys [name risk grant] :as tool} args]
  ;; Approval for the session covers later writes by the same tool, but only this exact command.
  (cond grant (str name " " (grant args)) (= risk :write) name :else (str name " " (tool/subject tool args))))

(defn decide
  "Returns {:action :allow|:ask|:deny, :reason text, :grantable? can be approved for the session}."
  [{:keys [db config session] :as ctx} {:keys [assess risk] :as tool} args]
  (let [subject (tool/subject tool args)
        rules (group-by :action (filter #(rule-matches? % tool subject) (:rules config)))
        {:keys [deny ask always? confirm]} (when assess (assess ctx args))
        [action reason] (default-action (:mode config) risk
                                        (= 1 (:tainted (store/session db (:id session)))))
        [action reason] (if (and confirm (= action :allow)) [:ask confirm] [action reason])]
    (cond
      deny {:action :deny :reason deny}
      (= action :deny) {:action :deny :reason reason}
      (:deny rules) {:action :deny :reason "a rule in config.edn forbids it"}
      always? {:action :ask :reason ask}
      (:ask rules) {:action :ask :reason "a rule in config.edn asks first"}
      (some :match (:allow rules)) {:action :allow}
      ask {:action :ask :reason ask}
      (:allow rules) {:action :allow}
      (= action :allow) {:action :allow}
      (store/granted? db (:id session) (grant-subject tool args)) {:action :allow}
      :else {:action :ask :reason reason :grantable? true})))
