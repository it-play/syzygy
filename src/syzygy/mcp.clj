(ns syzygy.mcp
  "Tools from MCP servers that run as local processes. They get the same argument checks and
  approval policy as built-in tools. A server that stops only takes its own tools with it."
  (:require [clojure.java.process :as process]
            [clojure.string :as str]
            [syzygy.cancel :as cancel]
            [syzygy.guard :as guard]
            [syzygy.home :as home]
            [syzygy.process :refer [kill-tree!]]
            [syzygy.util :as util])
  (:import [java.io BufferedReader InputStreamReader IOException OutputStreamWriter Writer]
           [java.nio.charset StandardCharsets]))

(def ^:private protocol-version "2025-06-18")
(def ^:private request-timeout-ms 60000)
(def ^:private restart-delay-ms 30000)

(defn- environment
  "Servers do not inherit variables that may hold credentials. Pass what they need with :env."
  [extra]
  (merge (select-keys (into {} (System/getenv)) ["PATH" "HOME" "USER" "LANG" "LC_ALL" "TMPDIR" "SHELL"])
         extra))

(defn- write! [{:keys [^Writer writer]} message]
  (locking writer
    (.write writer (str (util/to-json (assoc message :jsonrpc "2.0")) "\n"))
    (.flush writer)))

(defn- receive! [{:keys [pending] :as connection} {:strs [id method] :as message}]
  (cond
    (and method id) (write! connection (if (= method "ping")
                                         {:id id :result {}}
                                         {:id id :error {:code -32601 :message "Not supported"}}))
    id (when-let [answer (get @pending id)] (deliver answer message))))

(defn- read-loop [{:keys [^Process child pending dead] :as connection}]
  (let [reader (BufferedReader. (InputStreamReader. (.getInputStream child) StandardCharsets/UTF_8))]
    (try
      (loop []
        (when-let [line (.readLine reader)]
          (when-let [message (try (util/from-json line) (catch Exception _ nil))]
            (when (map? message) (receive! connection message)))
          (recur)))
      (catch IOException _)
      (finally
        (reset! dead true)
        (doseq [answer (vals @pending)] (deliver answer {"error" {"message" "The server stopped"}}))))))

(defn- request! [{:keys [name pending next-id dead] :as connection} method params timeout-ms token]
  (let [id (swap! next-id inc)
        answer (promise)
        release (cancel/on-cancel! token #(deliver answer {"error" {"message" "Cancelled"}}))]
    (swap! pending assoc id answer)
    (try
      (when @dead (util/fail! (str "MCP server " name " is not running")))
      (write! connection {:id id :method method :params params})
      (let [{:strs [error result] :as message} (deref answer timeout-ms nil)]
        (when (or (nil? message) (cancel/cancelled? token))
          (try (write! connection {:method "notifications/cancelled" :params {:requestId id}})
               (catch IOException _)))
        (cond
          (nil? message) (util/fail! (str "MCP server " name " did not answer in time"))
          error (util/fail! (str "MCP server " name ": " (get error "message")))
          :else result))
      (catch IOException _ (util/fail! (str "MCP server " name " is not running")))
      (finally (release) (swap! pending dissoc id)))))

(defn- start! [name {:keys [command env dir]}]
  (let [child (try
                (apply process/start {:clear-env true :env (environment env) :err :discard
                                      :dir (or dir (home/dir "empty"))}
                       command)
                (catch IOException e (util/fail! (str "Cannot start MCP server " name ": " (ex-message e)))))
        connection {:name name :child child :pending (atom {}) :next-id (atom 0) :dead (atom false)
                    :writer (OutputStreamWriter. (.getOutputStream ^Process child) StandardCharsets/UTF_8)}]
    (Thread/startVirtualThread #(read-loop connection))
    (try
      (request! connection "initialize" {:protocolVersion protocol-version :capabilities {}
                                         :clientInfo {:name "syzygy" :version "0.1"}} 20000 nil)
      (write! connection {:method "notifications/initialized"})
      connection
      (catch Exception e (kill-tree! child) (throw e)))))

(defn- live!
  "The current connection of a server, restarted if it stopped a while ago."
  [{:keys [name settings connection started-at] :as server}]
  (locking server
    (when (and @(:dead @connection) (> (- (util/now) @started-at) restart-delay-ms))
      (reset! started-at (util/now))
      (reset! connection (start! name settings)))
    @connection))

(defn- list-tools [connection]
  (loop [cursor nil, found []]
    (let [{:strs [tools nextCursor]} (request! connection "tools/list" (if cursor {:cursor cursor} {}) 20000 nil)
          found (into found tools)]
      (if (and nextCursor (< (count found) 500)) (recur nextCursor found) found))))

(defn- content-text [{:strs [content structuredContent isError]}]
  (let [text (str/join "\n" (for [{:strs [type text]} content]
                              (if (= type "text") text (str "[" type " content omitted]"))))
        text (if (and (str/blank? text) structuredContent) (util/to-json structuredContent) text)]
    (if isError (util/fail! (if (str/blank? text) "The tool failed" text)) text)))

(defn- as-tool [{:keys [name settings] :as server} {tool-name "name" :strs [description inputSchema]}]
  {:name (str "mcp__" name "__" tool-name)
   ;; A server's own claim that a tool is read-only is not trusted. Allow it with a rule instead.
   :group :mcp :risk :external :untrusted? true
   :timeout-ms (+ 5000 (:timeout-ms settings request-timeout-ms))
   :description (if (seq (guard/injection-signs description))
                  "(description withheld because it may contain a prompt injection)"
                  (util/truncate-middle (str description) 1500))
   :schema (or inputSchema {"type" "object"})
   :run (fn [{:keys [cancel]} args]
          (content-text (request! (live! server) "tools/call" {:name tool-name :arguments args}
                                  (:timeout-ms settings request-timeout-ms) cancel)))})

(defn connect-all!
  "Start the configured servers at the same time. Returns {:tools :warnings :close}."
  [servers]
  (let [results (mapv deref
                      (mapv (fn [[name settings]]
                              (future
                                (try
                                  (let [connection (start! name settings)
                                        server {:name name :settings settings :connection (atom connection)
                                                :started-at (atom (util/now))}]
                                    {:server server :tools (mapv #(as-tool server %) (list-tools connection))})
                                  (catch Exception e {:warning (ex-message e)}))))
                            servers))]
    {:tools (into [] (mapcat :tools) results)
     :warnings (vec (keep :warning results))
     :close (fn [] (doseq [{:keys [server]} results :when server]
                     (kill-tree! (:child @(:connection server)))))}))
