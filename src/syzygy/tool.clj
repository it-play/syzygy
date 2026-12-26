(ns syzygy.tool
  "Tool definitions. A tool is a map:
    :name, :description, :schema  shown to the model
    :risk        :read, :write, :exec, :state, :external or :admin; decides the default policy
    :untrusted?  its output comes from outside the conversation
    :parallel?   safe to run at the same time as other parallel calls
    :subject     args -> the text that policy rules match and approvals show
    :assess      ctx, args -> {:deny reason}, {:ask reason} or nil; with :always? no rule lifts the question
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

(defn registry [tools]
  (into (sorted-map) (map (juxt :name identity)) tools))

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
