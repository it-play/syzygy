(ns syzygy.search
  "Substring search over the FTS5 trigram tables. Trigrams need three characters, so shorter
  terms, which are common in Korean, use LIKE."
  (:require [clojure.string :as str]
            [syzygy.db :as db]))

(defn- hangul? [term] (re-find #"\p{IsHangul}" term))

(defn terms
  "Split a query into groups of alternatives. A Korean word also matches without its last one or
  two characters, which are often particles or endings."
  [text]
  (->> (re-seq #"[\p{L}\p{N}_]+" (str/lower-case text))
       (filter #(or (hangul? %) (> (count %) 1)))
       distinct
       (map (fn [term]
              (cond-> [term]
                (and (hangul? term) (>= (count term) 3)) (conj (subs term 0 (dec (count term))))
                (and (hangul? term) (>= (count term) 4)) (conj (subs term 0 (- (count term) 2))))))))

(defn- condition [fts key needle]
  (if (>= (count needle) 3)
    [(str key " IN (SELECT rowid FROM " fts " WHERE " fts " MATCH ?)")
     (str "\"" needle "\"")]
    ["content LIKE ? ESCAPE '\\'"
     (str "%" (str/replace needle #"[%_\\]" #(str "\\" %)) "%")]))

(defn search
  "Return rows ordered by how many query terms they contain, then by recency."
  [db {:keys [table fts key where params limit]} text]
  (let [groups (take 24 (terms text))
        conditions (map (fn [needles] (map #(condition fts key %) needles)) groups)
        any-of (fn [group] (str "(" (str/join " OR " (map first group)) ")"))
        score (str/join " + " (map any-of conditions))
        values (mapcat #(map second %) conditions)]
    (when (seq groups)
      (apply db/query db
             (str "SELECT * FROM (SELECT *, " score " AS score FROM " table
                  (when where (str " WHERE " where)) ") WHERE score > 0"
                  " ORDER BY score DESC, " key " DESC LIMIT ?")
             (concat values params [limit])))))
