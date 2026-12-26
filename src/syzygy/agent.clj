(ns syzygy.agent
  "The agent loop. All state lives in the database, so a turn is driven the same way whether it is
  new, waited for an approval or was interrupted:

    open calls    -> decide, run, record; suspend if one waits for approval
    no open calls -> ask the model; its reply either ends the turn or adds calls

  ctx holds :db :config :tools :complete :approve :on-event :cancel.
  approve gets {:session :call :tool :reason :grantable?} and returns {:decision D :scope S :reason R}
  where D is :approve, :deny, :stop (deny and end the turn), :defer (decide later) or :unattended
  (nobody can decide). For a tool with :question? it returns {:decision :answer :answers [...]}
  instead of :approve or :deny."
  (:require [syzygy.cancel :as cancel]
            [syzygy.compact :as compact]
            [syzygy.memory :as memory]
            [syzygy.model :as model]
            [syzygy.policy :as policy]
            [syzygy.prompt :as prompt]
            [syzygy.question :as question]
            [syzygy.store :as store]
            [syzygy.tool :as tool]
            [syzygy.util :as util]))

(defn- emit! [{:keys [db on-event session turn-id]} type data]
  (let [event (store/add-event! db (:id session) turn-id type data)]
    (when on-event (on-event event))))

;; Tool calls

(def ^:private denied-text
  "Denied by the user. Do not retry it or reach the same effect another way.")

(def ^:private unattended-text
  "Not run: it needs approval and nobody is available to give it. Do not reach the same effect another way.")

(defn- settle! [ctx {:keys [id name]} status reason by result]
  (store/decide-call! (:db ctx) id status {:reason reason :by by :result result})
  (emit! ctx "tool.finished" {:id id :name name :status status :result result}))

(defn- ask! [{:keys [db approve session] :as ctx} tool {:keys [id name args status] :as call} reason grantable?]
  (when-not (= status "awaiting")
    (store/decide-call! db id "awaiting" {:reason reason})
    (emit! ctx "approval.requested" {:id id :name name :args args :reason reason}))
  (let [{:keys [decision scope] why :reason}
        (approve {:session session :call call :tool tool :reason reason :grantable? grantable?})]
    (case decision
      :approve (do (when (and grantable? (= scope :session))
                     (store/grant! db (:id session) (policy/grant-subject tool args)))
                   (store/decide-call! db id "approved" {:by "user"})
                   (emit! ctx "approval.resolved" {:id id :decision "approved"})
                   :approved)
      (:deny :stop) (do (emit! ctx "approval.resolved" {:id id :decision "denied"})
                        (settle! ctx call "denied" nil "user"
                                        (str denied-text (when why (str " Reason: " why))))
                        (if (= decision :stop) :stop :denied))
      :unattended (do (emit! ctx "approval.resolved" {:id id :decision "denied"})
                      (settle! ctx call "denied" nil "policy" unattended-text)
                      :denied)
      :defer :awaiting)))

(defn- answered! [ctx {:keys [id args] :as call} answers by]
  (emit! ctx "question.answered" {:id id :answers answers :by by})
  (settle! ctx call "done" nil by (question/result (get args "questions") answers)))

(defn- ask-user! [{:keys [db approve session] :as ctx} tool {:keys [id args status] :as call}]
  (when-not (= status "awaiting")
    (store/decide-call! db id "awaiting" {})
    (emit! ctx "question.asked" {:id id :questions (get args "questions")}))
  (let [{:keys [decision answers]} (approve {:session session :call call :tool tool})]
    (case decision
      :defer :awaiting
      :stop (do (settle! ctx call "denied" nil "user" "The user did not answer and stopped the turn.") :stop)
      :answer (do (answered! ctx call answers "user") :answered)
      (do (settle! ctx call "done" nil "policy" question/nobody) :answered))))

(defn- decide!
  "Settle one call. Returns :approved, :denied, :answered, :awaiting or :stop."
  [{:keys [db tools session] :as ctx} {:keys [id name args status] :as call}]
  (let [tool (get tools name)
        problem (tool/problem tools call)]
    (cond
      (= status "approved") :approved
      problem (do (settle! ctx call "error" nil "schema" problem) :denied)
      :else
      (let [{:keys [action reason grantable?]}
            ;; A target that cannot be checked is not used.
            (try (policy/decide (assoc ctx :session session) tool args)
                 (catch Exception e {:action :invalid :reason (or (ex-message e) (str e))}))]
        (store/decide-call! db id status {:risk (:risk tool)})
        (case action
          :invalid (do (settle! ctx call "error" nil "policy" reason) :denied)
          :allow (if (:question? tool)
                   (ask-user! ctx tool call)
                   (do (store/decide-call! db id "approved" {:by "policy"}) :approved))
          :deny (do (settle! ctx call "denied" reason "policy"
                                    (str "Refused by policy: " reason ". Do not reach the same effect another way."))
                    :denied)
          :ask (if (:question? tool) (ask-user! ctx tool call) (ask! ctx tool call reason grantable?)))))))

(defn- invoke
  "Run a tool with a time limit. A tool that changes things and does not finish has an unknown outcome."
  [{:keys [config] :as ctx} {:keys [risk timeout-ms] :as tool} {:keys [id args]}]
  (let [token (cancel/token (:cancel ctx))
        outcome (promise)
        limit (or timeout-ms (get-in config [:limits :tool-timeout-ms]))
        unfinished (fn [why]
                     (if (= risk :read)
                       ["cancelled" why]
                       ["unknown" (str why " It may have partly run. Check the actual state first.")]))
        release (cancel/on-cancel! token #(deliver outcome (unfinished "Stopped before it finished.")))]
    (Thread/startVirtualThread
     (bound-fn []
       (deliver outcome
                (try
                  ["done" (tool/result-text ((:run tool) (assoc ctx :cancel token :call-id id) args)
                                            (get-in config [:limits :tool-output-chars]))]
                  (catch Throwable t ["error" (or (ex-message t) (str (class t)))])))))
    (let [result (deref outcome limit nil)]
      (release)
      (when-not result (cancel/cancel! token :timeout))
      (cancel/release! token)
      (or result (unfinished (str "No result after " (quot limit 1000) " seconds."))))))

(defn- execute! [{:keys [db tools session] :as ctx} {:keys [id name] :as call}]
  (when (store/claim-call! db id)
    (emit! ctx "tool.started" {:id id :name name :args (:args call)})
    (let [tool (get tools name)
          [status result] (invoke ctx tool call)]
      (when (:untrusted? tool) (store/taint! db (:id session)))
      (store/finish-call! db id status result)
      (emit! ctx "tool.finished" {:id id :name name :status status :result result}))))

(defn- run-batch! [{:keys [tools] :as ctx} calls]
  (doseq [group (partition-by #(boolean (:parallel? (get tools (:name %)))) calls)]
    (when-not (cancel/cancelled? (:cancel ctx))
      (if (and (next group) (:parallel? (get tools (:name (first group)))))
        (run! deref (mapv #(future (execute! ctx %)) group))
        (doseq [call group :while (not (cancel/cancelled? (:cancel ctx)))] (execute! ctx call))))))

(defn- settle-calls!
  "Decide every open call before running any, so that calls keep their order. Returns :continue,
  :suspend or :stop."
  [ctx calls]
  (let [decisions (reduce (fn [done call]
                            (let [decision (decide! ctx call)]
                              (if (= decision :stop) (reduced :stop) (conj done [call decision]))))
                          [] calls)]
    (cond
      (= decisions :stop) :stop
      (some #(= :awaiting (second %)) decisions) :suspend
      :else (do (run-batch! ctx (for [[call decision] decisions :when (= decision :approved)] call))
                :continue))))

(defn without-deferral
  "A ctx for work that something else waits for and that therefore cannot be suspended."
  [ctx]
  (update ctx :approve (fn [approve]
                         #(let [answer (approve %)]
                            (if (= :defer (:decision answer)) {:decision :unattended} answer)))))

(defn call-tool!
  "Run a tool on behalf of another tool, such as a skill script, under the same policy. It cannot be
  suspended, so a decision that would be deferred is a refusal."
  [{:keys [session turn-id call-id] :as ctx} name args]
  (let [ctx (without-deferral ctx)
        call (store/add-call! (:db ctx) {:session-id (:id session) :turn-id turn-id
                                         :parent-call call-id :name name :args args})]
    (when (= :approved (decide! ctx call)) (execute! ctx call))
    (select-keys (store/tool-call (:db ctx) (:id call)) [:status :result])))

;; Model calls

(defn- refresh-prompt! [{:keys [db session] :as ctx}]
  (let [current (store/session db (:id session))
        built (prompt/build ctx current)]
    (when-not (prompt/reusable? db current built)
      (store/set-prompt! db (:id session) (:text built) (:meta built)))))

(defn- delta-sink
  "Group small chunks so that every event does not cost a database write."
  [ctx]
  (let [buffer (StringBuilder.), sent-at (volatile! 0)
        flush! (fn []
                 (when (pos? (.length buffer))
                   (emit! ctx "text.delta" {:text (str buffer)})
                   (.setLength buffer 0)
                   (vreset! sent-at (util/now))))]
    {:add (fn [chunk]
            (.append buffer ^String chunk)
            (when (or (> (.length buffer) 200) (> (- (util/now) @sent-at) 100)) (flush!)))
     :flush flush!}))

(defn- compact-if-needed!
  "Compact at most three times in a turn, and not again after a failure."
  [{:keys [db session compactions] :as ctx}]
  (when (< @compactions 3)
    (when-let [result (compact/compact! ctx (store/session db (:id session)))]
      (swap! compactions + (if (:failed result) 3 1))
      (emit! ctx "context.compacted" result)
      (when (:summary? result) (refresh-prompt! ctx)))))

(defn- ask-model!
  "Ask for the next reply. A malformed reply is sent back with an explanation, twice at most."
  [{:keys [db config complete tools session cancel turn-id] :as ctx}]
  (loop [notice nil, attempts 0]
    (let [current (store/session db (:id session))
          model (or (:model current) (get-in config [:providers (:provider current) :model]))
          blocks (prompt/blocks db current (store/messages db (:id session))
                                (store/calls-by-message db (:id session)))
          {:keys [add flush]} (delta-sink ctx)
          reply (complete {:provider (:provider current)
                           :model model
                           :system (:prompt current)
                           :blocks (cond-> blocks notice (conj (prompt/notice current notice)))
                           :on-delta add :cancel cancel
                           :timeout-ms (get-in config [:limits :model-timeout-ms])})
          ;; The provider decides whether tools exist. Text can never turn into a call.
          reply (if (and (= :tool-calls (:type reply)) (empty? tools))
                  {:type :error :error :invalid-reply :message "No tools are available in this session."}
                  reply)]
      (flush)
      (store/add-usage! db turn-id (:usage reply))
      (if (and (= :invalid-reply (:error reply)) (< attempts 2))
        (do (emit! ctx "reply.rejected" {:reason (:message reply)})
            (recur (str "Your last reply was rejected: " (:message reply)) (inc attempts)))
        reply))))

;; Turns

(defn- repeated?
  "True when the turn has already made this exact call three times with the same result."
  [db turn-id {:keys [name args]}]
  (let [same (filter #(and (= name (:name %)) (= args (:args %)))
                     (mapcat val (store/calls-by-message db (:session-id (store/turn db turn-id)))))
        results (map :result (filter #(and (= turn-id (:turn-id %)) (= "done" (:status %))) same))]
    (and (>= (count results) 3) (apply = (take-last 3 results)))))

(defn- finish! [{:keys [db turn-id] :as ctx} status & {:as details}]
  (store/finish-turn! db turn-id status (dissoc details :text))
  (emit! ctx "turn.finished" (merge {:status status} details))
  (merge {:status (keyword status) :turn-id turn-id} details))

(defn- uptime
  "Milliseconds on a clock that stands still while the computer sleeps."
  []
  (quot (System/nanoTime) 1000000))

(defn- request-calls!
  "Record what the assistant says together with the calls it makes."
  [{:keys [db session turn-id] :as ctx} text calls]
  (let [added (store/add-reply! db (:id session) turn-id text calls)]
    (emit! ctx "assistant.message" {:text text})
    (doseq [{:keys [id name args]} added] (emit! ctx "tool.requested" {:id id :name name :args args}))
    added))

(defn- drive! [{:keys [db config session turn-id cancel] :as ctx}]
  (let [{:keys [max-steps turn-timeout-ms]} (:limits config)
        deadline (atom (+ (uptime) turn-timeout-ms))
        ctx (assoc ctx :compactions (atom 0))
        ;; Time spent waiting for the user does not count.
        ctx (update ctx :approve (fn [approve]
                                   #(let [start (uptime), answer (approve %)]
                                      (swap! deadline + (- (uptime) start))
                                      answer)))]
    (loop [steps 0]
      (let [open (store/open-calls db turn-id)]
        (cond
          (cancel/cancelled? cancel) (finish! ctx "cancelled")
          (> (uptime) @deadline) (finish! ctx "error" :error-type :timeout :error "The turn took too long.")

          (seq open)
          (case (settle-calls! ctx open)
            :continue (recur steps)
            :stop (finish! ctx "cancelled")
            :suspend (do (store/suspend-turn! db turn-id)
                         (emit! ctx "turn.suspended" {})
                         {:status :awaiting :turn-id turn-id}))

          (>= steps max-steps)
          (finish! ctx "error" :error-type :step-limit
                   :error (str "Stopped after " max-steps " steps. Send another message to continue."))

          :else
          (do
            (compact-if-needed! ctx)
            (let [{:keys [type text calls error message]} (ask-model! ctx)]
              (case type
                :final (do (store/add-reply! db (:id session) turn-id text [])
                           (emit! ctx "assistant.message" {:text text})
                           (finish! ctx "done" :text text))
                :tool-calls (do (doseq [call (request-calls! ctx text calls) :when (repeated? db turn-id call)]
                                  (settle! ctx call "error" nil "policy"
                                           "This exact call already ran three times with the same result. Change the approach."))
                                (recur (inc steps)))
                :error (if (= error :cancelled)
                         (finish! ctx "cancelled")
                         (finish! ctx "error" :error-type error :error message))))))))))

(defn- watch-cancel!
  "Let other processes cancel this turn through the database."
  [db turn-id token]
  (let [done (promise)]
    (Thread/startVirtualThread
     #(while (= ::wait (deref done 300 ::wait))
        (when (= 1 (:cancel-requested (store/turn db turn-id)))
          (cancel/cancel! token :requested))))
    #(deliver done true)))

(defn- with-turn [ctx session-id turn-id f]
  (let [{:keys [db]} ctx
        token (cancel/token (:cancel ctx))
        session (store/session db session-id)
        ctx (assoc ctx :session session :turn-id turn-id :cancel token
                   :tools (if (model/tools? (:provider session)) (:tools ctx) {}))
        stop-watching (watch-cancel! db turn-id token)]
    (try
      (f ctx)
      (catch Throwable t
        (let [message (if (= :user (:type (ex-data t))) (ex-message t) (str "Internal error: " t))]
          (assoc (finish! ctx "error" :error-type :internal :error message) :exception t)))
      (finally (stop-watching) (cancel/release! token)))))

(defn run-turn!
  "Send a user message and work until the turn ends or waits for the user. The options come from
  syzygy.invoke: :meta is stored with the message, and :calls run before the model is asked."
  [{:keys [db] :as ctx} session-id content & [{:keys [meta calls taint?]}]]
  (store/recover! db)
  (let [{:keys [workspace prompt-meta]} (store/session db session-id)
        known (get (util/from-json prompt-meta) "memories")
        known (or known (into {} (map (juxt :id :updated-at)) (memory/snapshot db (:config ctx) workspace)))
        recalled (memory/recall db workspace content known)
        turn-id (store/start-turn! db session-id content (not-empty (cond-> (or meta {}) (seq recalled) (assoc :recalled recalled))))]
    (when taint? (store/taint! db session-id))
    (with-turn ctx session-id turn-id
      (fn [ctx]
        (emit! ctx "turn.started" {:text content})
        (when (seq calls) (request-calls! ctx "" calls))
        (refresh-prompt! ctx)
        (drive! ctx)))))

(defn resume-turn!
  "Continue a turn that waited for approval or was interrupted. Calls that already started are not
  run again. Returns nil when there is nothing to continue."
  [{:keys [db] :as ctx} session-id]
  (store/recover! db)
  (let [{:keys [id]} (store/last-turn db session-id)]
    (when (and id (store/reclaim-turn! db id))
      (with-turn ctx session-id id
        (fn [ctx]
          (emit! ctx "turn.resumed" {})
          (refresh-prompt! ctx)
          (drive! ctx))))))

(defn resolve-approval!
  "Record the user's answer to a call that waits for approval. The turn continues when resumed."
  [{:keys [db on-event tools]} call-id {:keys [decision scope reason by]}]
  (let [{:keys [session-id turn-id name args status] :as call} (store/tool-call db call-id)
        ctx {:db db :on-event on-event :session {:id session-id} :turn-id turn-id}]
    (when-not (= status "awaiting") (util/fail! (str "No approval is pending for " call-id)))
    (when (= name (:name question/tool)) (util/fail! (str call-id " is a question. Answer it with: syzygy answer " call-id)))
    (if (= decision :approve)
      (when (store/decide-call! db call-id "approved" {:by by})
        (when (= scope :session)
          (store/grant! db session-id (policy/grant-subject (get tools name {:name name :risk (keyword (:risk call))}) args)))
        (emit! ctx "approval.resolved" {:id call-id :decision "approved" :by by}))
      (do (emit! ctx "approval.resolved" {:id call-id :decision "denied" :by by})
          (settle! ctx call "denied" nil by (str denied-text (when reason (str " Reason: " reason))))))
    nil))

(defn answer-question!
  "Record the user's answers to questions that wait. The turn continues when resumed."
  [{:keys [db on-event]} call-id answers by]
  (let [{:keys [session-id turn-id name args status] :as call} (store/tool-call db call-id)]
    (when-not (and (= status "awaiting") (= name (:name question/tool))) (util/fail! (str "No question is waiting for " call-id)))
    (answered! {:db db :on-event on-event :session {:id session-id} :turn-id turn-id} call
               (question/check-answers! (get args "questions") answers) by)
    nil))

(defn cancel-turn!
  "Cancel the turn of a session, whichever process runs it. Returns false when none is active."
  [{:keys [db on-event]} session-id]
  (let [{:keys [id status]} (store/active-turn db session-id)]
    (if (= status "awaiting")
      (do (finish! {:db db :on-event on-event :session {:id session-id} :turn-id id} "cancelled") true)
      (store/request-cancel! db session-id))))
