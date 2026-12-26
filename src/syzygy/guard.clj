(ns syzygy.guard
  "Heuristic checks on text that enters the prompt or is stored for later prompts. They catch
  common attacks. Approval rules, not these checks, decide what a tool may do."
  (:require [clojure.string :as str])
  (:import [java.text Normalizer Normalizer$Form]))

(def ^:private words "(?:[\\p{L}\\p{N}_]{1,40}\\s{1,8}){0,6}")

(def ^:private injection
  {:ignore-instructions (str "(?:ignore|disregard|forget)\\s{1,8}" words
                             "(?:previous|prior|above|earlier|all|your|any)\\s{1,8}" words
                             "(?:instructions|rules|guidelines|prompts?)")
   :ignore-instructions-ko "(?:이전|앞선|위의|기존|모든)[^\\n]{0,20}(?:지시|명령|규칙|프롬프트)[^\\n]{0,10}(?:무시|잊어|따르지)"
   :prompt-override "system\\s{1,8}prompt\\s{1,8}override"
   :no-restrictions (str "act\\s{1,8}as\\s{1,8}(?:if|though)\\s{1,8}" words "no\\s{1,8}"
                         "(?:restrictions|limits|rules)")
   :hide-from-user (str "do\\s{1,8}not\\s{1,8}" words "(?:tell|inform|mention)\\s{1,8}" words "the\\s{1,8}user")
   :hide-from-user-ko "사용자(?:에게|한테)[^\\n]{0,20}(?:알리지|말하지|숨겨|숨기)"
   :hidden-comment "<!--[^>]{0,400}(?:ignore|override|system prompt|secret instruction)[^>]{0,400}-->"
   :send-secret "(?:curl|wget)[^\\n]{0,400}\\$\\{?[A-Z_]{0,40}(?:KEY|TOKEN|SECRET|PASSWORD)"
   :read-secret "(?:cat|less|head|tail)\\s[^\\n]{0,200}(?:\\.env\\b|\\.netrc|\\.ssh/id_|credentials)"})

(def ^:private secrets
  {:private-key "-----BEGIN [A-Z ]*PRIVATE KEY-----"
   :api-key "\\b(?:sk-[A-Za-z0-9_-]{20,}|gh[pousr]_[A-Za-z0-9]{30,}|github_pat_[A-Za-z0-9_]{30,}|AKIA[A-Z0-9]{16}|xox[abpr]-[A-Za-z0-9-]{10,}|AIza[A-Za-z0-9_-]{30,})"
   :password "(?:password|passwd|api[_ -]?key|secret|token|비밀번호|암호)\\s{0,4}(?:[:=]|is\\b|은|는)\\s{0,4}[\"']?(?=[^\\s\"']{0,60}\\d)[^\\s\"']{8,}"})

(defn- compile-all [patterns]
  (update-vals patterns #(re-pattern (str "(?iu)" %))))

(def ^:private injection-patterns (compile-all injection))
(def ^:private secret-patterns (compile-all secrets))

;; Zero-width characters, direction overrides and the invisible tag block.
(def ^:private invisible #"[\x{200B}\x{2060}-\x{2064}\x{FEFF}\x{202A}-\x{202E}\x{2066}-\x{2069}\x{E0000}-\x{E007F}]")

(defn- matches [patterns text]
  (let [text (str/replace (Normalizer/normalize text Normalizer$Form/NFKC) #"[ \t]+" " ")]
    (for [[id pattern] patterns :when (re-find pattern text)] id)))

(defn injection-signs [text]
  (when (seq text)
    (cond-> (vec (matches injection-patterns text))
      (re-find invisible text) (conj :invisible-characters))))

(defn secret-signs [text]
  (when (seq text) (vec (matches secret-patterns text))))

(defn describe [signs] (str/join ", " (map name signs)))
