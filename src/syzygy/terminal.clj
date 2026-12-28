(ns syzygy.terminal
  "The terminal as the interface needs it: single keys, the size, the width of text and colours. It
  uses stty, which every supported system has, instead of a native library."
  (:require [clojure.string :as str]
            [syzygy.util :as util])
  (:import [java.io FileDescriptor FileInputStream FileOutputStream]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.charset StandardCharsets]
           [java.util List]))

;; Width

(defn- wide? [cp]
  (let [cp (long cp)]
    (or (some (fn [[from to]] (<= (long from) cp (long to)))
              [[0x1100 0x115F] [0x2E80 0x303E] [0x3041 0xA4CF] [0xA960 0xA97C] [0xAC00 0xD7A3] [0xF900 0xFAFF] [0xFE10 0xFE19]
               [0xFE30 0xFE6F] [0xFF01 0xFF60] [0xFFE0 0xFFE6] [0x16FE0 0x18DFF] [0x1AFF0 0x1B2FF] [0x20000 0x3FFFD]])
        (Character/isEmojiPresentation (int cp)))))

(defn clusters
  "The characters as a reader counts them. An accent or a part of an emoji belongs to what it follows."
  [^String text]
  (if (every? #(< 31 (int %) 127) text) (map str text) (re-seq #"\X" text)))

(defn- cluster-width [^String cluster]
  (let [cp (.codePointAt cluster 0)]
    (cond (< 31 cp 127) 1
          (or (str/includes? cluster "\uFE0F") (wide? cp)) 2
          (contains? #{Character/NON_SPACING_MARK Character/ENCLOSING_MARK Character/FORMAT Character/CONTROL} (byte (Character/getType cp))) 0
          :else 1)))

(defn width
  "How many columns the text takes."
  [text]
  (transduce (map cluster-width) + (clusters (str text))))

;; A line on the screen is a list of spans, and a span is [style text].

(defn- cells [spans] (vec (for [[style text] spans, cluster (clusters text)] [style cluster (cluster-width cluster)])))

(defn- spans [cells] (mapv (fn [part] [(ffirst part) (str/join (map second part))]) (partition-by first cells)))

(defn- fitting
  "How many of the cells fit into the columns."
  [cells cols]
  (loop [n 0, used 0]
    (let [used (+ used (long (if (< n (count cells)) (nth (nth cells n) 2) (inc cols))))]
      (if (> used cols) n (recur (inc n) used)))))

(defn wrap
  "Break a line between words so that it fits. The lines after the first start with hang spaces."
  [line cols hang]
  (let [hang (if (< (* 2 hang) cols) hang 0), blank? #(= " " (second %))]
    (loop [rest (cells line), lines []]
      (let [first? (empty? lines)
            n (max 1 (fitting rest (if first? cols (- cols hang))))
            add #(conj lines (cond->> (spans %) (and (not first?) (pos? hang)) (into [[nil (str/join (repeat hang " "))]])))]
        (if (>= n (count rest))
          (add rest)
          (let [indent (count (take-while blank? rest))
                space (when-not (blank? (nth rest n)) (last (filter #(blank? (nth rest %)) (range indent n))))
                end (if space (inc space) n)]
            (recur (into [] (drop-while blank?) (subvec rest end)) (add (subvec rest 0 end)))))))))

(defn cut
  "Shorten a line that does not fit."
  [line cols]
  (let [cells (cells line)]
    (if (>= (fitting cells cols) (count cells)) line (conj (spans (subvec cells 0 (fitting cells (dec cols)))) [:dim "…"]))))

(def ^:private codes
  {:dim "2" :bold "1" :italic "3" :title "1;36" :accent "36" :code "36" :good "32" :bad "31" :warn "33" :mine "1"})

(defn ansi [line]
  (let [plain? (not (str/blank? (System/getenv "NO_COLOR")))]
    (str/join (for [[style text] line :let [code (get codes style)]]
                (if (and code (not (and plain? (str/includes? code "3")))) (str "\u001b[" code "m" text "\u001b[0m") text)))))

;; Keys

(def ^:private escapes
  {"[A" :up "OA" :up "[B" :down "OB" :down "[C" :right "OC" :right "[D" :left "OD" :left
   "[H" :home "OH" :home "[1~" :home "[7~" :home "[F" :end "OF" :end "[4~" :end "[8~" :end "[3~" :delete "[Z" :back-tab
   "[1;5C" :word-right "[1;3C" :word-right "f" :word-right "[1;5D" :word-left "[1;3D" :word-left "b" :word-left
   "\u007f" :kill-word "\b" :kill-word "d" :kill-word-right "\r" :newline "\n" :newline "[13;2u" :newline "[27;2;13~" :newline})

(def ^:private controls
  {\return :enter \newline :newline \tab :tab \u007f :backspace \backspace :backspace
   \u0001 :home \u0002 :left \u0003 :interrupt \u0004 :eof \u0005 :end \u0006 :right \u000b :kill-end \u000c :redraw
   \u000e :down \u0010 :up \u0015 :kill-start \u0017 :kill-word})

(defn keys-in
  "Read keys from what the terminal sent. Returns [keys, the start of an unfinished key]. Text is
  [:text \"…\"] and everything else is [:name]. After a pause, final? is true and nothing more belongs to it."
  [^String input final?]
  (loop [input input, found []]
    (let [escape (when (str/starts-with? input "\u001b") (subs input 1))]
      (cond
        (= "" input) [found ""]

        (some-> escape (str/starts-with? "[200~"))
        (let [end (.indexOf input "\u001b[201~")]
          (if (neg? end) [found input] (recur (subs input (+ end 6)) (conj found [:text (str/replace (subs input 6 end) #"\r\n?" "\n")]))))

        escape
        (if-let [sequence (re-find #"^(?:\[[0-9;?<=>]*[@-~]|O[A-Za-z]|[^\[O\u001b])" escape)]
          (recur (subs escape (count sequence)) (if-let [key (get escapes sequence)] (conj found [key]) found))
          (if (or final? (str/starts-with? escape "\u001b")) (recur escape (conj found [:escape])) [found input]))

        (< 31 (int (first input)) 127)
        (let [text (re-find #"^[^\p{Cntrl}]+" input)] (recur (subs input (count text)) (conj found [:text text])))

        (Character/isISOControl (.charAt input 0))
        (recur (subs input 1) (if-let [key (get controls (first input))] (conj found [key]) found))

        :else (let [text (re-find #"^[^\p{Cntrl}]+" input)] (recur (subs input (count text)) (conj found [:text text])))))))

(defn decode
  "Returns [text, the bytes of an unfinished character]."
  [^bytes data]
  (let [n (alength data)
        lead (first (filter #(not= 0x80 (bit-and 0xC0 (aget data %))) (range (dec n) (max -1 (- n 5)) -1)))
        size (when lead (let [b (bit-and 0xFF (aget data lead))] (cond (< b 0xC0) 1 (< b 0xE0) 2 (< b 0xF0) 3 :else 4)))
        end (if (and lead (> (+ (long lead) (long size)) n)) lead n)]
    [(String. data 0 (int end) StandardCharsets/UTF_8) (java.util.Arrays/copyOfRange data (int end) n)]))

;; The real terminal

(defn- stty [& args]
  (let [child (-> (ProcessBuilder. ^List (into ["stty"] args)) (.redirectInput ProcessBuilder$Redirect/INHERIT)
                  (.redirectErrorStream true) .start)
        output (str/trim (slurp (.getInputStream child)))]
    (if (zero? (.waitFor child)) output (util/fail! (str "stty: " output)))))

(defn open!
  "Returns functions for the terminal of this process, or nil when it cannot show the interface.
  :read! waits a tenth of a second and returns bytes, nil or :end."
  []
  (when (and (util/terminal?) (not (contains? #{nil "" "dumb"} (System/getenv "TERM"))))
    (when-let [saved (try (stty "-g") (catch Exception _ nil))]
      (let [in (FileInputStream. FileDescriptor/in), out (FileOutputStream. FileDescriptor/out)
            buffer (byte-array 65536), quick (volatile! 0)]
        {:read! (fn []
                  (let [start (System/nanoTime), n (.read in buffer)]
                    (cond (pos? n) (do (vreset! quick 0) (java.util.Arrays/copyOf buffer n))
                          ;; Nothing typed looks like the end of the input, but takes its time.
                          (> (- (System/nanoTime) start) 20000000) (do (vreset! quick 0) nil)
                          :else (when (> (long (vswap! quick inc)) 50) :end))))
         :write! (fn [^String text] (.write out (.getBytes text StandardCharsets/UTF_8)))
         :size (fn []
                 (let [[rows cols] (try (map parse-long (str/split (stty "size") #" ")) (catch Exception _ nil))]
                   [(if (and cols (pos? cols)) cols 80) (if (and rows (pos? rows)) rows 24)]))
         :raw! #(stty "-icanon" "-echo" "-isig" "-iexten" "-ixon" "-icrnl" "min" "0" "time" "1")
         :restore! #(stty saved)}))))
