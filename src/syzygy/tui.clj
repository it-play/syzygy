(ns syzygy.tui
  "The terminal interface. The conversation is ordinary text above, so the terminal can scroll,
  search and copy it. Only the part at the bottom is redrawn: the running work, the input and the
  choices. Keys and events change a state without side effects, and view turns the state into lines."
  (:require [clojure.string :as str]
            [syzygy.cancel :as cancel]
            [syzygy.chat :as chat]
            [syzygy.markdown :as markdown]
            [syzygy.question :as question]
            [syzygy.render :as render]
            [syzygy.terminal :as terminal]
            [syzygy.util :as util])
  (:import [java.io PrintWriter Writer]
           [java.text BreakIterator]
           [java.util.concurrent TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(def initial {:text "" :at 0 :menu 0 :history [] :queued [] :running [] :calls {} :seen #{} :live "" :answer {:cols 80} :out [] :effects [] :cols 80 :rows 24})

;; What moves up into the conversation. A line is {:spans :hang}, with :raw? when the terminal may
;; break it, or :cut? when its end does not matter.

(defn- empty-line? [{:keys [spans raw?]}] (and (not raw?) (every? #(str/blank? (second %)) spans)))

(defn- block
  "Add lines, set apart from what is not of the same kind."
  [state kind lines]
  (if (empty? lines)
    state
    (reduce (fn [state line]
              (if (and (empty-line? line) (:gap? state)) state (-> state (update :out conj line) (assoc :gap? (empty-line? line)))))
            (assoc state :kind kind :gap? (:gap? state true))
            (cond->> lines (or (= kind :user) (not= kind (:kind state))) (cons {:spans []})))))

(defn- note [state style text] (block state :note (for [line (str/split-lines text)] {:hang 2 :spans [[style line]]})))

(defn- stream
  "Take a piece of an answer. Complete lines move up at once."
  [state text]
  (let [lines (str/split (str (:live state) text) #"\n" -1)
        [answer shown] (reduce (fn [[answer shown] line] (let [[answer more] (markdown/step answer line)] [answer (into shown more)]))
                               [(:answer state) []] (butlast lines))]
    (-> state (assoc :answer answer :live (last lines) :streamed? true) (block :answer shown))))

(defn- end-stream [state]
  (let [state (cond-> state (not (str/blank? (:live state))) (stream "\n"))
        [_ held] (markdown/finish (:answer state))]
    (-> state (block :answer held) (assoc :answer {:cols (:cols state)} :live "" :streamed? false))))

(defn- user-lines [text]
  (map (fn [mark line] {:hang 2 :spans [[:accent mark] [:mine line]]}) (cons "❯ " (repeat "  ")) (str/split-lines text)))

(defn- subject
  "What a call is about, on one line."
  [args]
  (cond
    (not (map? args)) (str args)
    (get args "tasks") (str/join " / " (map #(get % "goal") (get args "tasks")))
    :else (let [main (some #(when (contains? args %) %) ["command" "path" "query" "url" "name"])]
            (str/join " " (cond->> (for [[k v] (dissoc args main "content" "old_text" "new_text")] (str k "=" (if (string? v) v (util/to-json v))))
                            main (cons (get args main)))))))

(defn- changes [{:strs [old_text new_text content]}]
  (concat (for [line (some-> old_text str/split-lines)] {:hang 4 :spans [[:bad (str "  - " line)]]})
          (for [line (some-> (or new_text content) str/split-lines)] {:hang 4 :spans [[:good (str "  + " line)]]})))

(defn- shortened [n lines]
  (let [left (- (count lines) n)]
    (concat (map #(assoc % :cut? true) (take n lines)) (when (pos? left) [{:spans [[:dim (str "  … " left " more lines")]]}]))))

(defn- call-lines [{:keys [name args status result own? seen?]}]
  (let [indent (if own? "" "  "), done? (= "done" status)
        failed? (or (not done?) (and (= name "shell") (not (re-find #"^exit 0\b" (str result)))))]
    (cons {:hang (+ 2 (count indent))
           :spans [[(if failed? :bad :good) (str indent "● ")] [:bold name] [nil (str " " (util/one-line (subject args) 300))]]}
          (cond
            (not done?) [{:hang 4 :spans [[:bad (str indent "  " status ": " (util/one-line result 300))]]}]
            (not own?) nil
            (= name "shell") (shortened 4 (for [line (str/split-lines (str/replace-first result #"^exit 0\n?" "")) :when (not (str/blank? line))]
                                            {:spans [[:dim (str "  " line)]]}))
            (and (contains? #{"edit_file" "write_file"} name) (not seen?)) (shortened 12 (changes args))))))

(defn on-event
  "Show an event of the session own, or of one of its subagents."
  [state own {:keys [type data session-id]} now]
  (let [own? (= own session-id), {:keys [id name text status]} data]
    (case type
      "text.delta" (cond-> state own? (stream text))
      "assistant.message" (cond-> state own? (-> (cond-> (not (:streamed? state)) (stream (str text))) end-stream))
      "tool.requested" (assoc-in state [:calls id] data)
      "tool.started" (cond-> (update state :running conj (assoc data :own? own? :since now)) own? end-stream)
      "tool.finished" (let [call (merge (get-in state [:calls id]) (first (filter #(= id (:id %)) (:running state))) data {:own? own? :seen? (contains? (:seen state) id)})]
                        (cond-> (-> state (update :calls dissoc id) (update :seen disj id) (update :running (partial filterv #(not= id (:id %)))))
                          ;; The answer of the user is already there.
                          (not (or (= "ask_user" name) (and (:seen? call) (= "denied" status)))) (block :tool (call-lines call))))
      "subagent.started" (block state :tool [{:hang 4 :spans [[:accent "  + "] [:bold (or (:agent data) "subagent")] [nil (str " " (util/one-line (:goal data) 200))]]}])
      "context.compacted" (note state :dim (if-let [failed (:failed data)] (str "Could not shorten the conversation: " failed)
                                               (str "Conversation shortened to about " (:after data) " tokens.")))
      "reply.rejected" (-> state end-stream (note :dim (str "Reply rejected, asking again: " (:reason data))))
      "turn.finished" (if own?
                        (let [state (assoc (end-stream state) :running [] :calls {})]
                          (case status "error" (note state :bad (str "Error: " (:error data))) "cancelled" (note state :dim "Stopped.") state))
                        state)
      state)))

;; The input

(defn- layout
  "The input as rows. Each knows the index of its first character."
  [text cols]
  (loop [[cluster & more] (terminal/clusters text), i 0, row {:from 0 :shown "" :width 0}, rows []]
    (if-not cluster
      (conj rows row)
      (let [after (+ i (count cluster)), shown (if (= "\t" cluster) "  " cluster), width (terminal/width shown)]
        (cond (= "\n" cluster) (recur more after {:from after :shown "" :width 0} (conj rows row))
              (> (+ (long (:width row)) width) cols) (recur more after {:from i :shown shown :width width} (conj rows row))
              :else (recur more after (-> row (update :shown str shown) (update :width + width)) rows))))))

(defn- caret
  "Returns [rows, row and column of the cursor]."
  [{:keys [text at cols]}]
  (let [rows (layout text (max 4 (- cols 3)))
        row (last (keep-indexed (fn [i {:keys [from]}] (when (<= from at) i)) rows))]
    [rows row (terminal/width (str/replace (subs text (:from (nth rows row)) at) "\t" "  "))]))

(defn- put [state text at] (assoc state :text text :at at :menu 0 :past nil :menu-off? false))

(defn- edit [{:keys [^String text at] :as state} key typed]
  (let [at (long at)
        chars (doto (BreakIterator/getCharacterInstance) (.setText text))
        back (if (zero? at) 0 (.preceding chars at)), ahead (if (= at (count text)) at (.following chars at))
        word-back (- at (count (re-find #"\S*\s*$" (subs text 0 at)))), word-ahead (+ at (count (re-find #"^\s*\S*" (subs text at))))
        start (inc (.lastIndexOf text "\n" (dec at))), end (let [i (.indexOf text "\n" at)] (if (neg? i) (count text) i))
        delete (fn [from to] (put state (str (subs text 0 from) (subs text to)) from))]
    (case key
      :text (let [typed (str/replace typed #"[\p{Cntrl}&&[^\n\t]]" "")] (put state (str (subs text 0 at) typed (subs text at)) (+ at (count typed))))
      :newline (put state (str (subs text 0 at) "\n" (subs text at)) (inc at))
      :backspace (delete back at)
      :delete (delete at ahead)
      :kill-word (delete word-back at)
      :kill-word-right (delete at word-ahead)
      :kill-start (delete start at)
      :kill-end (delete at end)
      :left (assoc state :at back)
      :right (assoc state :at ahead)
      :word-left (assoc state :at word-back)
      :word-right (assoc state :at word-ahead)
      :home (assoc state :at start)
      :end (assoc state :at end)
      state)))

(defn- vertical
  "Move the cursor by one row, or return nil at the edge."
  [{:keys [text] :as state} step]
  (let [[rows row col] (caret state), target (+ row step)]
    (when (< -1 target (count rows))
      (let [{:keys [from]} (nth rows target)
            end (if-let [following (get rows (inc target))]
                  (cond-> (:from following) (= \newline (get text (dec (:from following)))) dec)
                  (count text))]
        (assoc state :at (loop [[cluster & more] (terminal/clusters (subs text from end)), at from, used 0]
                           (if (or (nil? cluster) (>= used col)) at (recur more (+ at (count cluster)) (+ used (long (terminal/width cluster)))))))))))

(defn- recall [{:keys [history past] :as state} step]
  (let [target (+ (or past (count history)) step)]
    (cond (= target (count history)) (let [draft (or (:draft state) "")] (put state draft (count draft)))
          (< -1 target (count history)) (let [text (nth history target)]
                                          (assoc (put (cond-> state (nil? past) (assoc :draft (:text state))) text (count text)) :past target :menu-off? true))
          :else state)))

(defn- matches
  "The commands that the input could become."
  [{:keys [text commands menu-off?]}]
  (when (and (not menu-off?) (re-matches #"/\S*" text))
    (filterv #(str/starts-with? (:command %) (str/lower-case text)) commands)))

(defn- effect [state & effects] (update state :effects into effects))

(defn- submit [state text]
  (if (and (:busy state) (contains? #{"/exit" "/quit"} text))
    (effect state [:interrupt] [:leave])
    (-> (put state "" 0) (update :queued conj text) (update :history conj text))))

(defn- complete [state {:keys [command]}] (put state (str command " ") (inc (count command))))

(defn- needs-more? [{:keys [kind hint]}] (or (= :agent kind) (and hint (not (str/starts-with? hint "[")))))

(defn- interrupt
  "Stop the turn. Messages that waited for its end return to the input."
  [state]
  (let [text (str/join "\n" (remove str/blank? (conj (:queued state) (:text state))))]
    (-> (put state text (count text)) (assoc :queued []) (effect [:interrupt]))))

(defn- input-key [{:keys [text at busy history] :as state} key typed now]
  (let [found (matches state), picked (get found (:menu state))]
    (case key
      :enter (cond (and picked (not= text (:command picked))) (if (needs-more? picked) (complete state picked) (submit state (:command picked)))
                   (and (pos? at) (= \\ (get text (dec at)))) (edit (edit state :backspace nil) :newline nil)
                   (str/blank? text) state
                   :else (submit state (str/trim text)))
      :tab (cond-> state picked (complete picked))
      (:up :down) (let [step (if (= key :up) -1 1)]
                    (if (next found)
                      (update state :menu #(mod (+ % step) (count found)))
                      (or (when-not (:past state) (vertical state step)) (recall state step))))
      :escape (cond (:stoppable? busy) (interrupt state) (seq found) (assoc state :menu-off? true) :else state)
      :interrupt (cond (:stoppable? busy) (interrupt state)
                       (not= "" text) (put state "" 0)
                       (< now (:leave-until state 0)) (effect state [:leave])
                       :else (assoc state :leave-until (+ now 2000)))
      :eof (if (= "" text) (effect state [:interrupt] [:leave]) (edit state :delete nil))
      :redraw (effect state [:clear])
      (edit state key typed))))

;; Questions and approvals. A dialog is {:title :options :multiple? :free? :hint :reply}. The answer is
;; {:chosen indexes}, {:text "…"} or nil when the user leaves it.

(defn- open-dialog [{:keys [text at] :as state} dialog now]
  (assoc state :dialog (merge {:selected 0 :chosen #{} :since now} dialog) :kept [text at] :text "" :at 0))

(defn- answer [{:keys [dialog kept] :as state} value]
  (let [[text at] kept] (-> state (dissoc :dialog :kept) (put text at) (effect [:reply (:reply dialog) value]))))

(defn- dialog-key [{:keys [dialog text] :as state} key typed now]
  (let [{:keys [options selected chosen multiple? free? since]} dialog
        n (count options), select #(assoc-in state [:dialog :selected] (mod % n))]
    (cond
      (contains? #{:escape :interrupt :eof} key) (answer state nil)
      ;; What someone types just as a question appears belongs to their message and must not answer it.
      (< (- now since) 500) (if (= key :text) (update state :kept (fn [[text at]] [(str (subs text 0 at) typed (subs text at)) (+ at (count typed))])) state)
      (= key :enter) (answer state (cond (not (str/blank? text)) {:text (str/trim text)}
                                         (zero? n) {:text ""}
                                         (seq chosen) {:chosen (vec (sort chosen))}
                                         :else {:chosen [selected]}))
      (and (pos? n) (contains? #{:up :back-tab} key)) (select (dec selected))
      (and (pos? n) (contains? #{:down :tab} key)) (select (inc selected))
      (and multiple? (= [:text " " ""] [key typed text])) (update-in state [:dialog :chosen] (if (chosen selected) disj conj) selected)
      free? (edit state key typed)
      (= key :text) (if-let [i (or (some-> (parse-long typed) dec) (first (keep-indexed #(when (str/starts-with? (str/lower-case (:label %2)) (str/lower-case typed)) %1) options)))]
                      (cond-> state (< -1 i n) (answer {:chosen [i]}))
                      state)
      :else state)))

(defn on-key [state [key typed] now]
  ((if (:dialog state) dialog-key input-key) state key typed now))

;; Drawing

(defn- shown
  "Break a line for the screen. Control characters of tools and models never reach the terminal."
  [{:keys [spans hang raw? cut?]} cols]
  ;; A line can be a whole file. Only its start is needed when it is cut.
  (let [spans (for [[style text] spans :let [text (cond-> (str text) cut? (as-> text (subs text 0 (min (count text) (* 8 cols)))))]] [style (render/printable (str/replace (str text) #"[\n\t]" {"\n" " " "\t" "    "}))])]
    (cond raw? [spans] cut? [(terminal/cut spans cols)] :else (terminal/wrap spans cols (or hang 0)))))

(defn- around
  "At most n items around index i. Returns [items, index of the first]."
  [items i n]
  (let [from (max 0 (min (- i (quot n 2)) (- (count items) n)))] [(take n (drop from items)) from]))

(defn- seconds [since now] (let [s (quot (- now since) 1000)] (if (< s 60) (str s "s") (str (quot s 60) "m " (mod s 60) "s"))))

(defn- activity [{:keys [live answer running busy queued cols rows]} now]
  (let [mark (str (nth "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" (mod (quot now 100) 10)) " ")
        wrapped (fn [lines] (mapcat #(shown % cols) lines))]
    (concat
     (take-last (max 2 (- rows 14)) (wrapped (concat (take-last 3 (for [row (:rows answer)] {:cut? true :spans [[:dim row]]}))
                                                     (when-not (str/blank? live) (let [[_ lines] (markdown/step answer live)]
                                                                                   (map #(dissoc % :raw?) (if (seq lines) lines [{:spans [[:dim live]]}])))))))
     (wrapped (for [{:keys [name args own? since]} (take-last 6 running)]
                {:cut? true :spans [[:accent (str (when-not own? "  ") mark)] [:bold name] [nil (str " " (util/one-line (subject args) 300))] [:dim (str "  " (seconds since now))]]}))
     (when busy (wrapped [{:cut? true :spans [[:accent mark] [:dim (str (:label busy) "… " (seconds (:since busy) now) (when (:stoppable? busy) " · esc to stop"))]]}]))
     (wrapped (for [text queued] {:cut? true :spans [[:dim (str "  waiting: " (util/one-line text 300))]]})))))

(defn- choices [items selected cols n]
  (let [[visible from] (around items selected n)
        room (reduce max 0 (map #(terminal/width (first %)) items))]
    (apply concat (map-indexed (fn [i [label description]]
                                 (let [here? (= selected (+ from i)), style (when here? :accent)]
                                   (shown {:hang (+ 4 (min room 30)) :spans [[style (if here? "❯ " "  ")]
                                                                             [style (str label (str/join (repeat (- (min room 30) (terminal/width label)) " ")))]
                                                                             [:dim (when-not (str/blank? description) (str "  " description))]]}
                                          cols)))
                               visible))))

(defn- input-lines
  "Returns [lines, row and column of the cursor]."
  [state n hint]
  (let [[rows row col] (caret state), [visible from] (around rows row n)]
    [(map-indexed (fn [i {:keys [shown]}]
                    (terminal/cut (cond-> [[:accent (if (zero? (+ from i)) "❯ " "  ")] [nil (render/printable shown)]] (= "" (:text state)) (conj [:dim hint])) (:cols state)))
                  visible)
     (- row from) (+ 2 (long col))]))

(defn view
  "The part at the bottom as {:lines :row :col}. Without a row there is no cursor to show."
  [{:keys [dialog cols rows status menu] :as state} now]
  (let [rule [[[:dim (str/join (repeat cols "─"))]]]
        above (activity (cond-> state dialog (dissoc :busy)) now)
        above (cond->> above (and (:kind state) (not (:gap? state))) (cons []))
        [input row col] (input-lines state (max 1 (min 8 (quot rows 3))) (or (:hint dialog) ""))
        [lines row]
        (if dialog
          (let [{:keys [title options selected chosen multiple? free?]} dialog
                head (concat above rule (shown {:spans [[:bold title]]} cols)
                             (choices (map-indexed (fn [i {:keys [label description]}]
                                                     [(str (inc i) ". " (when multiple? (if (chosen i) "[x] " "[ ] ")) label) description]) options)
                                      selected cols (max 2 (- rows 10))))
                keys (str/join " · " (remove nil? [(when (seq options) "↑↓ to choose") (when multiple? "space to select") "enter to confirm" "esc to stop"]))]
            [(concat head (when free? input) (shown {:cut? true :spans [[:dim keys]]} cols)) (when free? (+ (count head) (long row)))])
          (let [found (matches state), head (concat above rule)]
            [(concat head input rule
                     (cond (seq found) (choices (for [{:keys [command hint description]} found] [(str command (when hint (str " " hint))) (util/one-line description 200)])
                                                menu cols (max 2 (min 8 (- rows 8))))
                           (< now (:leave-until state 0)) (shown {:cut? true :spans [[:dim "Press Ctrl-C again to leave."]]} cols)
                           :else (shown {:cut? true :spans [[:dim status]]} cols)))
             (+ (count head) (long row))]))
        over (max 0 (- (count lines) (dec rows)))]
    {:lines (vec (drop over lines)) :row (when (and row (>= row over)) (- row over)) :col col}))

;; Carrying it out

(defn- erase
  "Go back to the start of what was drawn and clear it. A narrower terminal has broken its lines."
  [{:keys [widths row col]} cols]
  (when widths
    (let [up (reduce + (quot col cols) (map #(max 1 (quot (+ % cols -1) cols)) (take row widths)))]
      (str "\r" (when (pos? up) (str "\u001b[" up "A")) "\u001b[J"))))

(defn- paint! [{:keys [state drawn terminal now]}]
  (let [{:keys [out cols paused?] :as current} @state]
    (when-not paused?
      (let [{:keys [lines row col] :as view} (view current (now)), last-row (dec (count lines))]
        (when (or (seq out) (not= [view cols] (:shown @drawn)))
          ((:write! terminal)
           (str "\u001b[?2026h\u001b[?25l" (erase @drawn cols)
                (str/join (for [line out, part (shown line cols)] (str (terminal/ansi part) "\r\n")))
                (str/join "\r\n" (map terminal/ansi lines)) "\r"
                (when (and row (< row last-row)) (str "\u001b[" (- last-row row) "A"))
                (when row (str (when (pos? col) (str "\u001b[" col "C")) "\u001b[?25h")) "\u001b[?2026l"))
          (swap! state assoc :out [])
          (reset! drawn {:shown [view cols] :widths (mapv #(terminal/width (str/join (map second %))) lines) :row (or row last-row) :col (if row col 0)}))))))

(defn- change!
  "Change the state, carry out what follows from it and draw."
  [{:keys [state lock drawn terminal turn]} f & args]
  (locking lock
    (let [{:keys [effects]} (apply swap! state f args)]
      (swap! state assoc :effects [])
      (doseq [[kind reply value] effects]
        (case kind
          :reply (deliver reply value)
          ;; Stopping waits for programs, and they may still report something.
          :interrupt (when-let [token @turn] (Thread/startVirtualThread #(cancel/cancel! token :user)))
          :leave (swap! state assoc :leaving? true)
          :clear (do ((:write! terminal) "\u001b[2J\u001b[H") (reset! drawn nil))))
      (paint! {:state state :drawn drawn :terminal terminal :now util/now})
      (.notifyAll ^Object lock))))

(defn- read-keys!
  "Read keys until the interface closes. The gate is held by whoever may read from the terminal."
  [{:keys [terminal state resized? ^ReentrantLock gate] :as ui}]
  (loop [bytes (byte-array 0), unfinished ""]
    (.lock gate)
    (let [data (try (if (:closed? @state) :closed ((:read! terminal))) (finally (.unlock gate)))]
      (when (compare-and-set! resized? true false)
        (let [[cols rows] ((:size terminal))] (change! ui #(-> % (assoc :cols cols :rows rows) (assoc-in [:answer :cols] cols)))))
      (case data
        :closed nil
        :end (change! ui #(effect (cond-> % (:dialog %) (answer nil)) [:interrupt] [:leave]))
        (let [[text bytes] (if data (terminal/decode (byte-array (concat bytes data))) ["" bytes])
              [keys unfinished] (terminal/keys-in (str unfinished text) (nil? data)), now (util/now)]
          (when (or (seq keys) (:busy @state) (:leave-until @state))
            (change! ui (fn [state] (reduce #(on-key %1 %2 now) state keys))))
          (recur bytes unfinished))))))

(defn- listen!
  "Without keys nobody could leave, so a failure here ends the conversation."
  [{:keys [state ^Object lock] :as ui}]
  (try (read-keys! ui)
       (catch Throwable t
         (locking lock
           (some-> @state :dialog :reply (deliver nil))
           (swap! state assoc :failure t)
           (.notifyAll lock)))))

(defn- writer
  "Text that other code prints goes above the input, a line at a time."
  ^PrintWriter [ui kind style]
  (let [buffer (StringBuilder.)
        add (fn [^String text]
              (locking buffer
                (.append buffer text)
                (let [end (.lastIndexOf buffer "\n")]
                  (when-not (neg? end)
                    (let [lines (str/split (.substring buffer 0 end) #"\n" -1)]
                      (.delete buffer 0 (inc end))
                      (change! ui block kind (for [line lines] {:hang 2 :spans [[style line]]})))))))]
    (PrintWriter. (proxy [Writer] []
                    (write ([x] (add (cond (string? x) x (number? x) (str (char x)) :else (String. ^chars x))))
                      ([x from n] (add (if (string? x) (subs x from (+ (long from) (long n))) (String. ^chars x (int from) (int n))))))
                    (flush [])
                    (close [])))))

(defn- next-message!
  "Wait for a message. Returns nil when the user leaves."
  [{:keys [state ^Object lock] :as ui}]
  (locking lock
    (loop []
      (let [{:keys [queued leaving? failure]} @state]
        (cond failure (throw (ex-info "The terminal interface failed. syzygy --plain works without it." {:type :user} failure))
              leaving? nil
              (seq queued) (let [text (first queued)] (change! ui #(-> % (update :queued subvec 1) (block :user (user-lines text)))) text)
              :else (do (.wait lock) (recur)))))))

(defn- ask! [{:keys [asking] :as ui} dialog]
  (locking asking
    (let [reply (promise)] (change! ui open-dialog (assoc dialog :reply reply) (util/now)) @reply)))

(defn- busy! [ui label stoppable? f]
  (change! ui assoc :busy {:label label :since (util/now) :stoppable? stoppable?})
  (try (f) (finally (change! ui dissoc :busy))))

(defn- approval-lines [{:keys [session call reason]}]
  (let [{:keys [name args]} call]
    (concat [{:hang 2 :spans [[:warn "? "] [:bold name] [nil (str " needs approval: " reason)] [:dim (when (pos? (:depth session)) " (subagent)")]]}]
            (if (contains? #{"edit_file" "write_file"} name)
              (cons {:hang 2 :spans [[nil (str "  " (get args "path"))]]} (changes (update-vals args #(util/truncate-middle (str %) 6000))))
              (for [line (str/split-lines (chat/call-text call))] {:hang 4 :spans [[nil (str "  " line)]]})))))

(defn- approve! [{:keys [asking] :as ui} {:keys [grantable?] {:keys [name args]} :call :as request}]
  (locking asking
    (change! ui update :seen conj (:id (:call request)))
    (change! ui block :approval (let [lines (approval-lines request), n (count lines)]
                                  ;; The end matters as much as the start.
                                  (if (<= n 60) lines (concat (take 45 lines) [{:spans [[:warn (str "  … " (- n 60) " lines not shown …")]]}] (take-last 15 lines)))))
    (let [options (cond-> [["Allow once" {:decision :approve}]]
                    grantable? (conj ["Allow for the rest of this conversation" {:decision :approve :scope :session}])
                    true (conj ["Deny" {:decision :deny}]))
          {:keys [chosen text] :as answer} (ask! ui {:title (str "Allow " name (when (= name "shell") " to run this") "?") :free? true
                                                     :options (for [[label] options] {:label label}) :hint "or type what to do instead"})
          number (when text (some-> (re-matches #"\d" text) parse-long dec))
          decision (cond (nil? answer) {:decision :stop}
                         (or chosen (get options number)) (second (nth options (or (first chosen) number)))
                         :else (chat/decision text grantable?))]
      (change! ui block :approval [(case (:decision decision)
                                     :approve {:spans [[:good (str "  Allowed" (when (:scope decision) " for the rest of this conversation"))]]}
                                     {:hang 2 :spans [[:bad "  Denied"] [:dim (some->> (:reason decision) (str ": "))]]})])
      decision)))

(defn- questions! [ui questions]
  (loop [[{:strs [question options multiple] :as current} & more] questions, answers []]
    (if-not current
      {:decision :answer :answers answers}
      (let [{:keys [chosen text] :as answer}
            (ask! ui {:title question :multiple? multiple :free? true :hint (if (seq options) "or answer in your own words" "your answer, or enter to skip")
                      :options (when (seq options) (concat (for [{:strs [label description]} options] {:label label :description description}) [{:label "Skip"}]))})
            typed (cond (nil? answer) nil (some #{(count options)} chosen) "" chosen (str/join "," (map inc chosen)) :else text)
            parsed (when typed (try (question/parse-answer current typed) (catch clojure.lang.ExceptionInfo e (change! ui note :warn (ex-message e)) :again)))]
        (case parsed
          nil {:decision :stop}
          :again (recur (cons current more) answers)
          (do (change! ui block :question [{:hang 2 :spans [[:accent "? "] [:bold question]]}
                                           {:hang 4 :spans [[nil (str "  " (case (get parsed "status") "skipped" "(skipped)" (or (get parsed "text") (str/join ", " (get parsed "chosen")))))]]}])
              (recur more (conj answers parsed))))))))

(def ^:private keys-help
  "Enter sends a message, also while the agent works: it then waits for its turn.
Alt-Enter, Ctrl-J or \\ before Enter starts a new line. ↑ and ↓ bring back earlier messages.
Esc stops the current turn. Ctrl-D, or Ctrl-C twice, leaves.")

(def ^:private modes-on "\u001b[?2004h")
(def ^:private modes-off "\u001b[?2004l\u001b[?25h")

(defn- hand-over!
  "Give the terminal to another program while f runs."
  [{:keys [^ReentrantLock gate lock state drawn terminal] :as ui} f]
  (.lock gate)
  (try
    (locking lock
      ((:write! terminal) (str (erase @drawn (:cols @state)) modes-off))
      (reset! drawn nil)
      (swap! state assoc :paused? true))
    ((:restore! terminal))
    (try (f) (finally ((:raw! terminal)) ((:write! terminal) modes-on) (change! ui dissoc :paused?)))
    (finally (.unlock gate))))

(defn- functions
  "What a conversation needs from an interface. syzygy.chat/plain has the same for a simple terminal."
  [{:keys [turn asking] :as ui}]
  {:read #(next-message! ui)
   :printer (fn [id] #(change! ui on-event id % (util/now)))
   :interruptible (fn [ctx f]
                    (let [token (cancel/token (:cancel ctx))]
                      (reset! turn token)
                      (try (busy! ui "Working" true #(f (assoc ctx :cancel token)))
                           (finally (reset! turn nil) (cancel/release! token)))))
   :approve (fn [{:keys [call tool] :as request}]
              (if (:question? tool) (locking asking (questions! ui (get-in call [:args "questions"]))) (approve! ui request)))
   :yes? (fn [question] (= [0] (:chosen (ask! ui {:title question :options [{:label "Yes"} {:label "No"}]}))))
   :choose (fn [title options] (first (:chosen (ask! ui {:title title :options options}))))
   :waiting (fn [label f] (busy! ui label false f))
   :hand-over #(hand-over! ui %)
   :greet (fn [provider] (change! ui block :title [{:spans [[:title (str "Syzygy " (util/version))]]} {:spans [[:dim (str "with " provider ". Type a message, or / for commands.")]]}]))
   :help keys-help
   :describe (fn [{:keys [provider workspace commands mode] {:keys [model effort]} :choice}]
               (change! ui assoc :commands (vec commands)
                        :status (str/join " · " (remove nil? [provider model (when effort (str effort " effort"))
                                                            (when-not (contains? #{nil :ask} mode) (str (name mode) " mode")) (util/tilde workspace)]))))
   :remember #(change! ui assoc :history (vec %))
   :transcript (fn [messages]
                 (change! ui #(reduce (fn [state {:keys [role content]}]
                                        (if (= role "user") (block state :user (user-lines content)) (end-stream (stream state content))))
                                      % messages)))})

(defn- start! [terminal]
  (let [[cols rows] ((:size terminal))]
    {:terminal terminal :state (atom (-> initial (assoc :cols cols :rows rows) (assoc-in [:answer :cols] cols))) :lock (Object.) :asking (Object.)
     :gate (ReentrantLock. true) :drawn (atom nil) :turn (atom nil) :resized? (atom false)}))

(defn- close! [{:keys [^ReentrantLock gate state lock drawn terminal]}]
  ;; Keeping the gate leaves everything that is typed from now on to the shell.
  (.tryLock gate 500 TimeUnit/MILLISECONDS)
  (locking lock
    (when-not (:closed? @state)
      (swap! state assoc :closed? true :paused? true)
      ((:write! terminal) (str (erase @drawn (:cols @state)) modes-off))
      ((:restore! terminal)))))

(defn run-on
  "Call f with the interface on this terminal. Whatever f prints appears in the conversation."
  [terminal f]
  (let [ui (start! terminal), hook (Thread. #(close! ui))]
    (.addShutdownHook (Runtime/getRuntime) hook)
    (try
      ((:raw! terminal))
      ((:write! terminal) modes-on)
      (let [resized (sun.misc.Signal. "WINCH"), previous (sun.misc.Signal/handle resized (reify sun.misc.SignalHandler (handle [_ _] (reset! (:resized? ui) true))))]
        (try
          (doto (Thread. #(listen! ui) "keys") (.setDaemon true) .start)
          (binding [*out* (writer ui :text nil), *err* (writer ui :note :dim)] (f (functions ui)))
          (finally (sun.misc.Signal/handle resized previous))))
      (finally
        (close! ui)
        (try (.removeShutdownHook (Runtime/getRuntime) hook) (catch IllegalStateException _))))))

(defn run
  "Call f with the interface, or with the plain one where the terminal is too simple for it."
  [f]
  (if-let [terminal (terminal/open!)] (run-on terminal f) (f chat/plain)))
