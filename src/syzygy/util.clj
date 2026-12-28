(ns syzygy.util
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.security MessageDigest SecureRandom]
           [java.util HexFormat]))

(defn fail!
  "Throw an error whose message is safe to show to the user."
  ([message] (fail! message {}))
  ([message data] (throw (ex-info message (merge {:type :user} data)))))

(defn now [] (System/currentTimeMillis))

(defn to-json [value]
  (json/write-str value :escape-unicode false :escape-slash false))

(defn from-json [text]
  (when text (json/read-str text)))

(def ^:private random (SecureRandom.))

(defn random-hex [n]
  (let [bytes (byte-array n)]
    (.nextBytes ^SecureRandom random bytes)
    (.formatHex (HexFormat/of) bytes)))

(defn new-id [prefix] (str prefix "_" (random-hex 6)))

(defn sha256 [^String text]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256") (.getBytes text "UTF-8"))))

(defn truncate-middle
  "Keep the start and end of long text and say how much was left out."
  [^String text limit]
  (if (<= (count text) limit)
    text
    (let [head (long (* 0.7 limit))
          tail (- limit head)]
      (str (subs text 0 head)
           "\n[... " (- (count text) limit) " characters omitted ...]\n"
           (subs text (- (count text) tail))))))

(defn one-line [text limit]
  (let [line (str/trim (str/replace (str text) #"\s+" " "))]
    (if (> (count line) limit) (str (subs line 0 (max 0 (- limit 1))) "…") line)))

(defn glob-match?
  "Match text against a pattern in which * stands for any characters."
  [pattern text]
  (let [regex (str/join ".*" (map #(java.util.regex.Pattern/quote %)
                                  (str/split pattern #"\*" -1)))]
    (boolean (re-matches (re-pattern (str "(?is)" regex)) text))))

(defn terminal?
  "Whether a person can type answers."
  []
  (boolean (when-let [console (System/console)]
             ;; Since Java 22 a console exists even without a terminal.
             (try (.isTerminal console) (catch IllegalArgumentException _ true)))))

(defn tilde
  "A path as people write it."
  [path]
  (let [home (System/getProperty "user.home"), path (str path)]
    (if (or (= path home) (str/starts-with? path (str home "/"))) (str "~" (subs path (count home))) path)))

(defn version
  "Written into the JAR by build.clj."
  []
  (if-let [file (io/resource "syzygy/version.txt")] (str/trim (slurp file)) "development"))
