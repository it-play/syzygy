(ns syzygy.model
  "One model call through an official CLI. The CLI only produces the next reply: its own tools,
  settings and sessions are off, and it runs in an empty directory."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.util :as util]))

(def capabilities
  ":structured providers enforce a reply schema, which is what makes tool requests possible.
  A :text provider returns prose. It is shown to the user and never read as a request."
  {"claude" {:reply :structured :streaming? true}
   "codex" {:reply :structured :streaming? false}
   "copilot" {:reply :text :streaming? true}})

(defn tools? [id] (= :structured (:reply (capabilities id))))

;; Every field is required and arguments is a string because Codex accepts only strict schemas.
(def reply-schema
  {"type" "object"
   "additionalProperties" false
   "required" ["kind" "text" "calls"]
   "properties"
   (array-map
    "kind" {"type" "string" "enum" ["tool_calls" "final"]}
    "text" {"type" "string"}
    "calls" {"type" "array"
             "items" {"type" "object"
                      "additionalProperties" false
                      "required" ["name" "arguments"]
                      "properties" (array-map
                                    "name" {"type" "string"}
                                    "arguments" {"type" "string"
                                                 "description" "JSON object encoded as a string"})}})})

(defn- error [type message] {:type :error :error type :message message})

(defn- parse-arguments [text]
  (let [value (try (util/from-json text) (catch Exception _ nil))]
    (if (map? value) value {"$invalid" (util/one-line text 200)})))

(defn parse-reply
  "Turn a schema-conforming reply into :final or :tool-calls. Anything else is an error."
  [{:strs [kind text calls] :as reply}]
  (cond
    (not (and (map? reply) (string? text) (sequential? calls)))
    (error :invalid-reply "The reply does not have the fields kind, text and calls.")

    (and (= kind "final") (empty? calls)) {:type :final :text text}

    (and (= kind "tool_calls") (seq calls)
         (every? #(and (string? (get % "name")) (string? (get % "arguments"))) calls))
    {:type :tool-calls :text text
     :calls (mapv (fn [{:strs [name arguments]}] {:name name :args (parse-arguments arguments)}) calls)}

    :else (error :invalid-reply "kind must be final with no calls, or tool_calls with at least one call.")))

(defn classify-error [message]
  (condp re-find (str message)
    #"(?i)unknown option|unexpected argument|unrecognized|invalid value .* for|unknown feature|unsupported" :unsupported-option
    #"(?i)usage limit|rate.?limit|hit your .*limit|limit reached|quota|too many requests|\b429\b|out of .*(credits|usage)" :usage-limit
    #"(?i)not logged in|log ?in|sign in|unauthori[sz]ed|authenticat|token.*expired|\b401\b|credentials" :auth
    #"(?i)too long|context.*(length|window|exceed)|maximum.*tokens" :context-overflow
    #"(?i)network|connect|timed? ?out|overloaded|\b5\d\d\b|unavailable" :network
    :provider))

(defn- decodable-end
  "Index after the last complete character of the JSON string that starts at start, and whether
  its closing quote was reached."
  [^StringBuilder buffer start]
  (let [n (.length buffer)
        surrogate? #(re-matches #"(?i)\\ud[89ab]..(?:.*)" (.substring buffer % (min n (+ % 6))))]
    (loop [i (long start)]
      (if (>= i n)
        [n false]
        (case (.charAt buffer i)
          \" [i true]
          \\ (let [size (cond (>= (inc i) n) 2
                             (not= \u (.charAt buffer (inc i))) 2
                             ;; Do not split a pair such as \ud83d\ude00.
                             (surrogate? i) 12
                             :else 6)]
               (if (> (+ i size) n) [i false] (recur (+ i (long size)))))
          (recur (inc i)))))))

(defn text-streamer
  "Returns a function that takes chunks of an unfinished JSON reply and passes the decoded text
  field to on-delta as it grows."
  [on-delta]
  (let [buffer (StringBuilder.), position (volatile! nil)]
    (fn [chunk]
      (.append buffer ^String chunk)
      (when (nil? @position)
        (let [matcher (re-matcher #"\"text\"\s*:\s*\"" buffer)]
          (when (.find matcher) (vreset! position (.end matcher)))))
      (when (number? @position)
        (let [start @position, [end closed?] (decodable-end buffer start)]
          (when (> end start)
            (on-delta (util/from-json (str "\"" (.substring buffer start end) "\""))))
          (vreset! position (if closed? :done end)))))))

(defn- read-claude [on-delta]
  (let [stream (text-streamer on-delta), state (atom {})]
    {:on-event
     (fn [{:strs [type event] :as line}]
       (case type
         "stream_event" (when-let [chunk (get-in event ["delta" "partial_json"])] (stream chunk))
         "result" (let [{:strs [is_error result structured_output usage]} line]
                    (reset! state
                            {:usage {:input (+ (get usage "input_tokens" 0)
                                               (get usage "cache_creation_input_tokens" 0)
                                               (get usage "cache_read_input_tokens" 0))
                                     :cached (get usage "cache_read_input_tokens" 0)
                                     :output (get usage "output_tokens" 0)}
                             :reply structured_output
                             :failure (when (or is_error (nil? structured_output))
                                        (or (not-empty (str result)) (get line "subtype")
                                            "Claude Code returned no structured reply"))}))
         nil))
     :result (fn [] @state)}))

(defn- read-codex [_]
  (let [state (atom {})]
    {:on-event
     (fn [{:strs [type item usage] :as line}]
       (case type
         "item.completed" (case (get item "type")
                            "agent_message" (swap! state assoc :raw (get item "text"))
                            "error" (swap! state assoc :warning (get item "message"))
                            nil)
         ;; Codex also reports reconnects as errors. They do not matter once the turn completes.
         "turn.completed" (swap! state #(-> (dissoc % :failure)
                                            (assoc :usage {:input (get usage "input_tokens")
                                                           :cached (get usage "cached_input_tokens")
                                                           :output (get usage "output_tokens")})))
         "turn.failed" (swap! state assoc :failure (get-in line ["error" "message"] "Codex failed"))
         "error" (swap! state assoc :failure (get line "message" "Codex failed"))
         nil))
     :result (fn []
               (let [{:keys [raw]} @state]
                 (assoc @state :reply (try (util/from-json raw) (catch Exception _ raw)))))}))

(defn- read-copilot [on-delta]
  (let [state (atom {})]
    {:on-event
     (fn [{:strs [type data] :as line}]
       (case type
         "assistant.message_delta" (on-delta (get data "deltaContent" ""))
         "assistant.message" (when-let [text (not-empty (get data "content"))]
                               (swap! state update :text #(if % (str % "\n\n" text) text)))
         "session.error" (swap! state assoc :failure (get data "message" "Copilot failed"))
         "result" (when-not (zero? (get line "exitCode" 0))
                    (swap! state update :failure #(or % "Copilot failed")))
         nil))
     :result (fn [] @state)}))

(defn- claude-input [blocks]
  ;; One content block for each conversation block lets the next call reuse the cached prefix.
  (util/to-json {:type "user" :message {:role "user" :content (for [b blocks] {:type "text" :text b})}}))

(def ^:private codex-features
  ["shell_tool" "unified_exec" "apps" "plugins" "browser_use" "computer_use" "image_generation"
   "multi_agent" "goals" "hooks" "tool_suggest"])

(defn- request [id {:keys [system blocks model]} ^java.io.File temp]
  (let [file (fn [name text] (let [f (io/file temp name)] (spit f text) (str f)))
        ;; Files keep the prompt, which contains memories, out of the process list.
        system-file (when-not (= id "copilot") (file "system.md" system))]
    (case id
      "claude" {:args (cond-> ["--print" "--safe-mode" "--tools" "" "--no-session-persistence"
                               "--system-prompt-file" system-file
                               "--input-format" "stream-json" "--output-format" "stream-json"
                               "--verbose" "--include-partial-messages"
                               "--json-schema" (util/to-json reply-schema)]
                        model (conj "--model" model))
                :input (str (claude-input blocks) "\n")
                :reader read-claude}
      "codex" {:args (-> ["exec" "--ignore-user-config" "--ignore-rules" "--sandbox" "read-only"
                          "--ephemeral" "--skip-git-repo-check" "--json"
                          "--output-schema" (file "schema.json" (util/to-json reply-schema))
                          "-c" (str "model_instructions_file=" (util/to-json system-file))
                          "-c" "web_search=\"disabled\"" "-c" "project_doc_max_bytes=0"]
                         (into (mapcat #(vector "--disable" %)) codex-features)
                         (cond-> model (conj "--model" model))
                         (conj "-"))
               :input (str/join "\n\n" blocks)
               :reader read-codex}
      "copilot" {:args ["--no-ask-user" "--no-auto-update" "--model" (or model "auto")
                        "--no-custom-instructions" "--disable-builtin-mcps"
                        "--deny-tool" "shell" "write" "read" "url" "memory"
                        "--no-color" "--output-format" "json"]
                 :input (str/join "\n\n" (cons system blocks))
                 :reader read-copilot})))

(def ^:private ready (atom {}))

(defn- check-login!
  "Check the login once every ten minutes. Returns an error or nil."
  [id]
  (when-not (> (get @ready id 0) (- (util/now) 600000))
    (let [{:keys [state message]} (provider/inspect id)]
      (if (= :error state)
        (error :auth message)
        (do (swap! ready assoc id (util/now)) nil)))))

(defn- interpret [id {:keys [status exit err]} {:keys [failure reply text usage]}]
  (let [message (or failure (when-not (zero? exit) (not-empty (str/trim err))))]
    (assoc
     (cond
       (= status :cancelled) (error :cancelled "Cancelled")
       (= status :timeout) (error :timeout "The model did not reply in time.")
       (or failure (not (zero? exit)))
       (error (classify-error message) (util/one-line (or message (str id " exited with code " exit)) 500))
       (tools? id) (parse-reply reply)
       (str/blank? text) (error :provider (str id " returned no text"))
       :else {:type :final :text text})
     :usage usage)))

(defn complete!
  "Ask a provider for the next reply. Returns one of
    {:type :final :text}, {:type :tool-calls :text :calls}, {:type :error :error :message}
  with :usage. It never retries and never switches to another provider."
  [{:keys [provider on-delta cancel timeout-ms] :as options}]
  (or (check-login! provider)
      (home/with-temp-dir
       (fn [temp]
         (let [{:keys [args input reader]} (request provider options temp)
               {:keys [on-event result]} (reader (or on-delta (fn [_])))
               outcome (process/run! (provider/command provider args)
                                     {:env (provider/provider-env (System/getenv))
                                      :dir (home/dir "empty")
                                      :input input :cancel cancel :timeout-ms timeout-ms
                                      :max-chars 20000
                                      :on-line #(when (str/starts-with? % "{")
                                                  (when-let [event (try (util/from-json %) (catch Exception _ nil))]
                                                    (on-event event)))})
               reply (interpret provider outcome (result))]
           (when (= :auth (:error reply)) (swap! ready dissoc provider))
           reply)))))
