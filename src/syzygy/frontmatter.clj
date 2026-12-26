(ns syzygy.frontmatter
  "Reads Markdown files that start with a YAML header between two --- lines, such as SKILL.md."
  (:require [clojure.string :as str]
            [syzygy.util :as util])
  (:import [org.snakeyaml.engine.v2.api Load LoadSettings]))

(defn- yaml [text]
  (let [settings (-> (LoadSettings/builder) (.setAllowDuplicateKeys true) (.setMaxAliasesForCollections 10) .build)]
    (.loadFromString (Load. settings) text)))

(defn- quote-values
  "Quote plain values that contain a colon. They are common, and other clients accept them, but
  they are not valid YAML."
  [header]
  (str/replace header #"(?m)^([A-Za-z_-]+):[ \t]+(?![\"'|>\[{])(\S.*:.*)$" (fn [[_ k v]] (str k ": " (util/to-json v)))))

(defn parse
  "Returns {:fields :body}, where fields maps names to parsed values."
  [text]
  (let [[_ header body] (re-matches #"(?s)\x{FEFF}?---[ \t]*\r?\n(.*?)\r?\n---[ \t]*(?:\r?\n(.*))?" text)
        fields (when header
                 (try (yaml header)
                      (catch Exception _ (try (yaml (quote-values header)) (catch Exception _ nil)))))]
    (when-not header (util/fail! "The file must start with a header between two --- lines"))
    (when-not (instance? java.util.Map fields) (util/fail! "The header is not valid YAML"))
    {:fields (into {} fields) :body (str/trim (or body ""))}))

(defn text
  "A field as one line of text, or nil."
  [fields k]
  (let [value (get fields k)]
    (when-not (or (nil? value) (coll? value) (instance? java.util.Collection value) (instance? java.util.Map value))
      (not-empty (str/trim (str/replace (str value) #"\s+" " "))))))

(defn words
  "A field that is either a YAML list or text separated by commas or spaces. An entry such as
  Bash(git *) counts as one."
  [fields k]
  (let [value (get fields k)]
    (if (instance? java.util.Collection value)
      (mapv str value)
      (vec (re-seq #"[^\s,(]+(?:\([^)]*\))?" (str value))))))
