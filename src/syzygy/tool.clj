(ns syzygy.tool
  "Tool definitions. A tool is a map:
    :name, :description, :schema  shown to the model
    :group       where it is listed; one of groups
    :risk        :read, :write, :exec, :state, :external or :admin; decides the default policy
    :untrusted?  its output comes from outside the conversation
    :parallel?   safe to run at the same time as other parallel calls
    :subject     args -> the text that policy rules match and approvals show
    :assess      ctx, args -> nil or what is special about this call:
                   {:deny reason}     refuse it
                   {:ask reason}      ask, unless a rule with :match allows it; with :always? ask in any case
                   {:confirm reason}  ask, unless a rule or an approval for the session allows it
    :grant       args -> what an approval for the session covers; the same subject by default
    :question?   answered by the user instead of being run
    :run         ctx, args -> text or data
    :timeout-ms  overrides the configured limit"
  (:require [clojure.string :as str]
            [syzygy.schema :as schema]
            [syzygy.util :as util]))

(defn object
  "Build an object schema. Properties whose name ends in ? are optional."
  [& kvs]
  (let [fields (partition 2 kvs)
        clean #(str/replace % #"\?$" "")]
    {"type" "object"
     "properties" (into (array-map) (map (fn [[k v]] [(clean k) v])) fields)
     "required" (vec (for [[k] fields :when (not (str/ends-with? k "?"))] k))
     "additionalProperties" false}))

(defn string [description & {:as extra}]
  (merge {"type" "string" "description" description} (update-keys extra name)))

(defn integer [description minimum maximum]
  {"type" "integer" "description" description "minimum" minimum "maximum" maximum})

(def groups
  (array-map :files "Files" :commands "Commands" :web "Web" :user "The user" :memory "Memory and history"
             :skills "Skills" :agents "Subagents" :jobs "Scheduled jobs" :mcp "Connected servers"))

(defn registry [tools]
  (into (sorted-map) (map (juxt :name identity)) tools))

(defn grouped
  "Pairs of a group title and its tools, in a fixed order."
  [tools]
  (let [by-group (group-by :group (vals tools))]
    (for [[group title] (concat groups [[nil "Other"]]) :let [found (by-group group)] :when found] [title found])))

(defn subject [{:keys [subject]} args]
  (if subject (str (subject args)) (util/to-json args)))

(defn problem
  "Explain why a call cannot be considered at all, or return nil."
  [tools {:keys [name args]}]
  (let [tool (get tools name)]
    (cond
      (nil? tool) (str "Unknown tool: " name ". Available: " (str/join ", " (keys tools)))
      (contains? args "$invalid") (str "Arguments are not a JSON object: " (get args "$invalid"))
      :else (when-let [errors (seq (schema/errors (:schema tool) args))]
              (str "Invalid arguments: " (str/join "; " errors))))))

(defn result-text [value limit]
  (util/truncate-middle
   (cond (nil? value) "(no output)"
         (string? value) (if (str/blank? value) "(no output)" value)
         :else (util/to-json value))
   limit))
