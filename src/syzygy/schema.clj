(ns syzygy.schema
  "The part of JSON Schema that tool arguments need. Values are parsed JSON with string keys."
  (:require [clojure.string :as str]))

(def ^:private type-checks
  {"object" map? "array" sequential? "string" string? "boolean" boolean? "null" nil?
   "integer" #(or (int? %) (and (number? %) (== % (Math/rint (double %)))))
   "number" number?})

(defn errors
  "Return readable problems, or an empty list when value satisfies schema."
  ([schema value] (errors schema value "arguments"))
  ([{:strs [type enum properties required additionalProperties items anyOf oneOf
            minLength maxLength minimum maximum minItems maxItems]} value at]
   (let [types (if (string? type) [type] type)]
     (cond
       (and (seq types) (not-any? #((get type-checks % (constantly true)) value) types))
       [(str at " must be " (str/join " or " types))]

       (and enum (not-any? #(= value %) enum))
       [(str at " must be one of " (str/join ", " (map pr-str enum)))]

       (and (or anyOf oneOf) (every? #(seq (errors % value at)) (or anyOf oneOf)))
       [(str at " does not match any allowed form")]

       (string? value)
       (cond-> []
         (and minLength (< (count value) minLength)) (conj (str at " is too short"))
         (and maxLength (> (count value) maxLength)) (conj (str at " is too long")))

       (number? value)
       (cond-> []
         (and minimum (< value minimum)) (conj (str at " must be at least " minimum))
         (and maximum (> value maximum)) (conj (str at " must be at most " maximum)))

       (sequential? value)
       (into (cond-> []
               (and minItems (< (count value) minItems)) (conj (str at " has too few items"))
               (and maxItems (> (count value) maxItems)) (conj (str at " has too many items")))
             (when items
               (mapcat (fn [i item] (errors items item (str at "[" i "]"))) (range) value)))

       (map? value)
       (concat
        (for [k required :when (not (contains? value k))] (str at "." k " is required"))
        (mapcat (fn [[k v]]
                  (cond
                    (contains? properties k) (errors (get properties k) v (str at "." k))
                    (false? additionalProperties) [(str at "." k " is not a known field")]
                    (map? additionalProperties) (errors additionalProperties v (str at "." k))))
                value))

       :else []))))
