(ns syzygy.markdown
  "Shows the Markdown of an answer in the terminal, one line at a time, so that text can appear while
  it is still being written. A shown line is {:spans :hang}, with :raw? when it must not be broken."
  (:require [clojure.string :as str]
            [syzygy.terminal :as terminal]))

(def ^:private marks
  #"`([^`]+)`|\*\*(\S(?:.*?\S)?)\*\*|(?<![\w*])\*(\S(?:[^*]*?\S)?)\*(?![\w*])|\[([^\]\[]+)\]\((\S+?)\)")

(defn inline
  "Style the marks within a line. A link always shows where it leads."
  [text style]
  (let [matcher (re-matcher marks text)]
    (loop [at 0, spans []]
      (if (.find matcher)
        (let [[_ code bold italic label url] (re-groups matcher)
              spans (cond-> spans (< at (.start matcher)) (conj [style (subs text at (.start matcher))]))]
          (recur (long (.end matcher))
                 (cond code (conj spans [:code code])
                       bold (conj spans [:bold bold])
                       italic (conj spans [:italic italic])
                       (= label url) (conj spans [:accent url])
                       :else (conj spans [style label] [:dim (str " (" url ")")]))))
        (cond-> spans (< at (count text)) (conj [style (subs text at)]))))))

(defn- cells [row] (mapv str/trim (str/split (str/replace (str/trim row) #"^\||(?<!\\)\|$" "") #"(?<!\\)\|" -1)))

(defn- plain [text] (str/join (map second (inline text nil))))

(defn- table
  "Align the columns. A table that is too wide becomes a list."
  [rows cols]
  (let [[header & body] (map cells (remove #(re-matches #"[\s|:-]+" %) rows))
        widths (apply mapv (fn [& texts] (reduce max (map #(terminal/width (plain (or % ""))) texts)))
                      (let [n (count header)] (map #(vec (take n (concat % (repeat "")))) (cons header body))))
        line (fn [row style] {:raw? true :spans (into [] cat (for [[text width] (map vector (concat row (repeat "")) widths)]
                                                               (conj (inline text style)
                                                                     [nil (str/join (repeat (+ 2 (- width (terminal/width (plain text)))) " "))])))})]
    (cond
      (empty? header) []
      (<= (reduce + (map #(+ 2 %) widths)) cols)
      (concat [(line header :bold) {:raw? true :spans [[:dim (str/join "  " (map #(str/join (repeat % "─")) widths))]]}] (map #(line % nil) body))
      :else (for [row body, [i name text] (map vector (range) header row)]
              {:hang 4 :spans (into [[nil (if (zero? i) "• " "  ")] [:bold (str (plain name) ": ")]] (inline text nil))}))))

(defn finish
  "Returns [state, the lines that were held back]."
  [{:keys [rows cols]}]
  [{:cols cols} (if (next rows) (table rows cols) (for [row rows] {:spans (inline row nil)}))])

(defn step
  "Take the next line of an answer. Returns [state, lines to show]. The state starts as {:cols n}."
  [{:keys [fence rows] :as state} line]
  (let [show (fn [& lines] [state lines])
        [_ marker] (re-find #"^\s*(`{3,}|~{3,})" line)]
    (cond
      fence (if (and marker (str/starts-with? marker fence)) [(dissoc state :fence) []] (show {:raw? true :spans [[nil "  "] [:code line]]}))
      (re-matches #"\s*\|.*\|\s*" line) [(update state :rows (fnil conj []) line) []]
      rows (let [[state before] (finish state), [state after] (step state line)] [state (concat before after)])
      marker [(assoc state :fence marker) []]
      :else
      (if-let [[_ text] (re-matches #"\s{0,3}#{1,6}\s+(.*?)\s*#*" line)]
        (show {:spans (inline text :title)})
        (if-let [[_ indent mark text] (re-matches #"(\s*)([-*+]|\d{1,3}[.)])\s+(.*)" line)]
          (let [start (str indent (if (re-find #"\d" mark) mark "•") " ")]
            (if (re-matches #"[-*\s]+" line)
              (show {:spans [[:dim (str/join (repeat 20 "─"))]]})
              (show {:hang (count start) :spans (into [[nil start]] (inline text nil))})))
          (cond
            (re-matches #"\s*(?:-{3,}|\*{3,}|_{3,})\s*" line) (show {:spans [[:dim (str/join (repeat 20 "─"))]]})
            (re-find #"^\s*>" line) (show {:hang 2 :spans (into [[:dim "│ "]] (inline (str/replace line #"^\s*>\s?" "") :dim))})
            :else (show {:spans (inline line nil)})))))))
