(ns syzygy.render
  "Shows events in the terminal. Answers go to stdout; everything else goes to stderr."
  (:require [clojure.string :as str]
            [syzygy.util :as util]))

(defn- printable
  "Drop control characters, so that tool output cannot move the cursor or hide text in a prompt."
  [text]
  (str/replace (str text) #"[\p{Cntrl}&&[^\n\t]]|[\x{200B}\x{202A}-\x{202E}\x{2060}-\x{2069}\x{FEFF}]" "�"))

(defn call-line [name args]
  (str name " " (util/one-line (printable (if (map? args)
                                            (str/join " " (for [[k v] args] (str k "=" (if (string? v) v (util/to-json v)))))
                                            args))
                               160)))

(defn say [& parts]
  (binding [*out* *err*] (println (printable (apply str parts)))))

(defn printer
  "Returns a function that shows the events of one session and the tool calls of its subagents."
  [session-id]
  (let [streamed (atom false), lock (Object.)
        end-line! #(when @streamed (println) (reset! streamed false))]
    (fn [{:keys [type data] from :session-id}]
      (let [own? (= from session-id)
            {:keys [text name args status result error reason goal failed after]} data
            indent (if own? "  " "    ")]
        (locking lock
          (case type
            "text.delta" (when own? (reset! streamed true) (print (printable text)) (flush))
            "assistant.message" (when (and own? (not @streamed) (not (str/blank? text)))
                                  (println (printable text)))
            nil)
          (when own? (when-not (= type "text.delta") (end-line!)))
          (case type
            "tool.started" (say indent "> " (call-line name args))
            "tool.finished" (when-not (= status "done")
                              (say indent "! " name " " status ": " (util/one-line result 200)))
            "approval.requested" (when-not own? (say indent "? " (call-line name args)))
            "subagent.started" (say "  + subagent " from ": " (when-let [agent (:agent data)] (str agent ": ")) (util/one-line goal 100))
            "context.compacted" (say (if failed
                                       (str "  (could not shorten the conversation: " failed ")")
                                       (str "  (conversation shortened to about " after " tokens)")))
            "reply.rejected" (say "  (reply rejected, asking again: " reason ")")
            "turn.finished" (when own?
                              (case status
                                "error" (say "Error: " error)
                                "cancelled" (say "Cancelled.")
                                nil))
            "turn.suspended" (when own? (say "Waiting for your decision. See: syzygy approvals"))
            nil))))))
