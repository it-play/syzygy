(ns syzygy.server
  "The interface for other clients: JSON-RPC 2.0 over POST /rpc and server-sent events over
  GET /events. It listens on the loopback address only. Every request needs a bearer token.

  Events are numbered and stored, so a client that reconnects with the last number it saw gets
  everything it missed, in order. They are read from the database, which means a client also sees
  turns that run in another process."
  (:require [clojure.string :as str]
            [syzygy.agent :as agent]
            [syzygy.db :as db]
            [syzygy.invoke :as invoke]
            [syzygy.runtime :as runtime]
            [syzygy.schedule :as schedule]
            [syzygy.store :as store]
            [syzygy.util :as util])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetAddress InetSocketAddress URLDecoder]
           [java.util.concurrent Executors]))

;; Clients

(defn add-client! [db name scope]
  (when-not (contains? #{"read" "control"} scope) (util/fail! "A scope is read or control"))
  (let [token (util/random-hex 32), id (util/new-id "k")]
    (db/insert! db :clients {:id id :name name :token-hash (util/sha256 token) :scope scope :created-at (util/now)})
    {:id id :token token}))

(defn clients [db] (db/query db "SELECT id, name, scope, created_at, last_seen_at FROM clients ORDER BY created_at"))

(defn remove-client! [db id]
  (when (zero? (db/exec! db "DELETE FROM clients WHERE id = ?" id)) (util/fail! (str "No client " id))))

(defn- authenticate [{:keys [db owner-hash]} header]
  (when-let [[_ token] (re-matches #"(?i)Bearer ([0-9a-f]{64})" (or header ""))]
    (let [hash (util/sha256 token)]
      (if (= hash owner-hash)
        {:name "owner" :scope "control"}
        (when-let [client (db/query-one db "SELECT * FROM clients WHERE token_hash = ?" hash)]
          (db/exec! db "UPDATE clients SET last_seen_at = ? WHERE id = ?" (util/now) (:id client))
          client)))))

;; Methods

(defn- public-session [session] (dissoc session :prompt :prompt-meta :boundary :pruned-to))

(defn- require-session [db id]
  (or (store/session db id) (util/fail! (str "No session " id))))

(def ^:private read-methods
  {"session.list" (fn [{:keys [db]} _]
                    (map public-session (store/sessions db {:kinds ["chat" "job"] :limit 100})))
   "session.get" (fn [{:keys [db]} {:strs [session_id]}]
                   {:session (public-session (require-session db session_id))
                    :turn (store/last-turn db session_id)
                    :messages (map #(select-keys % [:id :role :content :created-at]) (store/messages db session_id))
                    :last-event (store/last-event-seq db session_id)})
   "event.list" (fn [{:keys [db]} {:strs [session_id after limit]}]
                  (store/events-after db (:id (require-session db session_id)) (or after 0) (min 1000 (or limit 200))))
   "approval.list" (fn [{:keys [db]} _]
                     (map #(select-keys % [:id :session-id :session-title :name :args :reason :created-at])
                          (store/awaiting-calls db)))
   "question.list" (fn [{:keys [db]} _]
                     (for [{:keys [args] :as call} (store/awaiting-questions db)]
                       (assoc (select-keys call [:id :session-id :session-title :created-at]) :questions (get args "questions"))))
   "command.list" (fn [{:keys [db] :as ctx} {:strs [session_id]}]
                    (invoke/commands ctx (:workspace (require-session db session_id))))
   "job.list" (fn [{:keys [db]} _] (schedule/jobs db))
   "job.runs" (fn [{:keys [db]} {:strs [job_id]}] (schedule/runs db (:id (schedule/job db job_id)) 50))})

(defn- in-background! [{:keys [start-work]} f]
  (when-not (start-work f) (util/fail! "Syzygy is busy. Try again later.")))

(def ^:private control-methods
  {"session.create" (fn [{:keys [db config]} {:strs [provider workspace title]}]
                      (when-not (and workspace (.isDirectory (java.io.File. ^String workspace)))
                        (util/fail! "workspace must be an existing directory"))
                      {:session-id (store/create-session! db {:provider (runtime/choose-provider config provider)
                                                              :workspace workspace :title title})})
   "session.send" (fn [{:keys [db] :as ctx} {:strs [session_id text]}]
                    (require-session db session_id)
                    (when (str/blank? text) (util/fail! "text is empty"))
                    (store/recover! db)
                    (when (store/active-turn db session_id)
                      (util/fail! "The session already has a turn in progress"))
                    (let [prepared (invoke/prepare ctx (store/session db session_id) text)
                          after (store/last-event-seq db session_id)]
                      (in-background! ctx #(agent/run-turn! ctx session_id text prepared))
                      {:accepted true :after after}))
   "session.resume" (fn [{:keys [db] :as ctx} {:strs [session_id]}]
                      (require-session db session_id)
                      (when-not (= "interrupted" (:status (store/last-turn db session_id)))
                        (util/fail! "There is nothing to continue"))
                      (in-background! ctx #(agent/resume-turn! ctx session_id))
                      {:accepted true})
   "session.cancel" (fn [{:keys [db] :as ctx} {:strs [session_id]}]
                      (require-session db session_id)
                      {:cancelled (boolean (agent/cancel-turn! ctx session_id))})
   "approval.resolve" (fn [{:keys [client] :as ctx} {:strs [id decision scope reason]}]
                        (when-not (contains? #{"approve" "deny"} decision)
                          (util/fail! "decision must be approve or deny"))
                        (agent/resolve-approval! ctx id {:decision (keyword decision) :scope (keyword scope)
                                                         :reason reason :by (:name client)})
                        {:resolved true})
   "question.answer" (fn [{:keys [client] :as ctx} {:strs [id answers]}]
                       (agent/answer-question! ctx id answers (:name client))
                       {:answered true})})

(defn handle-rpc [ctx client {:strs [id method params]}]
  (let [reply #(merge {:jsonrpc "2.0" :id id} %)
        read-method (read-methods method)
        control-method (control-methods method)]
    (cond
      (not (or read-method control-method))
      (reply {:error {:code -32601 :message (str "Unknown method " method)}})

      (and control-method (not= "control" (:scope client)))
      (reply {:error {:code -32003 :message "This client may only read"}})

      :else
      (try
        (reply {:result ((or read-method control-method) (assoc ctx :client client) (or params {}))})
        (catch clojure.lang.ExceptionInfo e
          (reply {:error (if (= :user (:type (ex-data e)))
                           {:code -32000 :message (ex-message e)}
                           {:code -32603 :message "Internal error"})}))
        (catch Exception _ (reply {:error {:code -32603 :message "Internal error"}}))))))

;; HTTP

(defn- respond! [^HttpExchange exchange status body]
  (let [bytes (.getBytes ^String (util/to-json body) "UTF-8")]
    (.set (.getResponseHeaders exchange) "Content-Type" "application/json; charset=utf-8")
    (.sendResponseHeaders exchange status (count bytes))
    (with-open [out (.getResponseBody exchange)] (.write out bytes))))

(defn- query-params [^HttpExchange exchange]
  (into {} (for [pair (str/split (or (.getRawQuery (.getRequestURI exchange)) "") #"&")
                 :let [[k v] (str/split pair #"=" 2)] :when v]
             [k (URLDecoder/decode ^String v "UTF-8")])))

(defn- local-request?
  "Reject browsers: a web page must not reach this port, not even through a DNS name that resolves
  to the loopback address."
  [^HttpExchange exchange]
  (let [headers (.getRequestHeaders exchange)]
    (and (nil? (.getFirst headers "Origin"))
         (boolean (re-matches #"(127\.0\.0\.1|localhost)(:\d+)?" (or (.getFirst headers "Host") ""))))))

(defn- stream-events! [{:keys [db]} ^HttpExchange exchange]
  (let [{:strs [session after]} (query-params exchange)
        after (or (parse-long (or (.getFirst (.getRequestHeaders exchange) "Last-Event-ID") after "0")) 0)]
    (if-not (and session (store/session db session))
      (respond! exchange 404 {:error "No such session"})
      (do
        (doto (.getResponseHeaders exchange)
          (.set "Content-Type" "text/event-stream; charset=utf-8")
          (.set "Cache-Control" "no-store"))
        (.sendResponseHeaders exchange 200 0)
        (with-open [out (.getResponseBody exchange)]
          (let [write! #(do (.write out (.getBytes ^String % "UTF-8")) (.flush out))]
            (write! ": connected\n\n")
            (loop [after after, idle 0]
              (let [events (store/events-after db session after 200)]
                (doseq [{:keys [seq type] :as event} events]
                  (write! (str "id: " seq "\nevent: " type "\ndata: " (util/to-json event) "\n\n")))
                (cond
                  (clojure.core/seq events) (recur (:seq (last events)) 0)
                  ;; Writing is the only way to notice that the client has gone.
                  (>= idle 75) (do (write! ": still here\n\n") (recur after 0))
                  :else (do (Thread/sleep 200) (recur after (inc idle))))))))))))

(defn- handler [ctx]
  (reify HttpHandler
    (handle [_ exchange]
      (try
        (let [client (authenticate ctx (.getFirst (.getRequestHeaders exchange) "Authorization"))
              route [(.getRequestMethod exchange) (.getPath (.getRequestURI exchange))]]
          (cond
            (not (local-request? exchange)) (respond! exchange 403 {:error "Local clients only"})
            (nil? client) (respond! exchange 401 {:error "A valid token is required"})
            (= route ["GET" "/events"]) (stream-events! ctx exchange)
            (= route ["POST" "/rpc"])
            (let [body (.readNBytes (.getRequestBody exchange) 1000001)
                  request (when (<= (count body) 1000000)
                            (try (util/from-json (String. body "UTF-8")) (catch Exception _ nil)))]
              (if (and (map? request) (string? (get request "method")) (map? (get request "params" {})))
                (respond! exchange 200 (handle-rpc ctx client request))
                (respond! exchange 400 {:jsonrpc "2.0" :id nil :error {:code -32600 :message "Invalid request"}})))
            :else (respond! exchange 404 {:error "Not found"})))
        (catch java.io.IOException _)
        (catch Exception _ (try (respond! exchange 500 {:error "Internal error"}) (catch Exception _)))
        (finally (.close exchange))))))

(defn start! [ctx {:keys [port owner-token start-work]}]
  (let [server (HttpServer/create (InetSocketAddress. (InetAddress/getLoopbackAddress) (int port)) 0)]
    (.createContext server "/" (handler (assoc ctx :owner-hash (util/sha256 owner-token) :start-work start-work)))
    (.setExecutor server (Executors/newVirtualThreadPerTaskExecutor))
    (.start server)
    {:port (.getPort (.getAddress server)) :stop #(.stop server 0)}))
