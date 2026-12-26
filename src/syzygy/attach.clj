(ns syzygy.attach
  "A terminal client for the daemon. It uses only the public interface, so it also shows what
  another client has to do."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [syzygy.question :as question]
            [syzygy.render :refer [call-line printer say]]
            [syzygy.util :as util])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder
            HttpResponse HttpResponse$BodyHandlers]
           [java.util.stream Stream]))

(defn- ^HttpRequest$Builder request [{:strs [port token]} path]
  (-> (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port path)))
      (.header "Authorization" (str "Bearer " token))))

(def ^:private http (delay (HttpClient/newHttpClient)))

(defn call!
  "Call a method of the daemon and return its result."
  [daemon method params]
  (let [body (util/to-json {:jsonrpc "2.0" :id 1 :method method :params params})
        ^HttpResponse response
        (.send ^HttpClient @http
               (.build (.POST (request daemon "/rpc") (HttpRequest$BodyPublishers/ofString body)))
               (HttpResponse$BodyHandlers/ofString))
        {:strs [result error]} (util/from-json (.body response))]
    (when error (util/fail! (if (map? error) (get error "message") error)))
    result))

(defn follow!
  "Pass every event after a number to on-event, reconnecting where it left off, until it returns
  :stop. Returns the number of the last event."
  [daemon session-id after on-event]
  (loop [after after, failures 0]
    (let [seen (atom after)
          outcome (try
                    (let [^HttpResponse response
                          (.send ^HttpClient @http
                                 (.build (request daemon (str "/events?session=" session-id "&after=" after)))
                                 (HttpResponse$BodyHandlers/ofLines))]
                      (if (= 200 (.statusCode response))
                        (with-open [^Stream lines (.body response)]
                          ;; iterator-seq reads 32 lines ahead, which would hold events back.
                          (let [iterator (.iterator lines)]
                            (loop []
                              (if-not (.hasNext iterator)
                                :lost
                                (let [^String line (.next iterator)
                                      event (when (str/starts-with? line "data: ") (util/from-json (subs line 6)))]
                                  (when event (reset! seen (get event "seq")))
                                  (if (and event (= :stop (on-event event))) :stop (recur)))))))
                        (util/fail! (str "The daemon refused: " (.statusCode response)))))
                    (catch java.io.IOException _ :lost)
                    (catch java.io.UncheckedIOException _ :lost))]
      (cond
        (= outcome :stop) @seen
        (and (= @seen after) (>= failures 5)) (util/fail! "Lost the connection to the daemon")
        :else (do (Thread/sleep 500) (recur @seen (if (= @seen after) (inc failures) 0)))))))

(defn- event-map [event]
  {:type (get event "type") :session-id (get event "session-id")
   :data (update-keys (get event "data") keyword)})

(defn- approve!
  "Ask the user about a pending call. Returns true when they decided."
  [daemon {:keys [id name args reason]}]
  (say "\n" name " needs approval: " reason "\n    " (call-line name args))
  (binding [*out* *err*] (print "[y] approve  [n] deny  [enter] decide later: ") (flush))
  (when-let [decision (case (str/lower-case (str/trim (or (read-line) "")))
                        ("y" "yes") "approve"
                        ("n" "no") "deny"
                        nil)]
    (call! daemon "approval.resolve" {:id id :decision decision})
    true))

(defn- answer!
  "Ask the user the questions of a call. Returns true when they answered."
  [daemon {:keys [id questions]}]
  (when-let [answers (question/ask-in-terminal questions say (fn [prompt] (binding [*out* *err*] (print prompt) (flush)) (read-line)))]
    (call! daemon "question.answer" {:id id :answers answers})
    true))

(defn- watch!
  "Show events until the turn ends, or until it waits for a decision the user put off."
  [daemon session-id show after]
  (let [undecided? (atom false)]
    (follow! daemon session-id after
             (fn [event]
               (let [{:keys [type data] :as event} (event-map event)]
                 (case type
                   ;; The user has just typed this message.
                   "turn.started" nil
                   "approval.requested" (do (show event)
                                            (when-not (approve! daemon data) (reset! undecided? true)))
                   "question.asked" (when-not (answer! daemon data) (reset! undecided? true))
                   "turn.suspended" (when @undecided? (show event) :stop)
                   "turn.finished" (do (show event) :stop)
                   (show event)))))))

(defn run!
  "Show the session from a given event on, then take messages for it."
  [daemon session-id after]
  (let [show (printer session-id)
        {:strs [turn last-event]} (call! daemon "session.get" {:session_id session-id})
        waiting (fn [method decide!]
                  (when (= "awaiting" (get turn "status"))
                    (for [call (call! daemon method {}) :when (= session-id (get call "session-id"))]
                      #(decide! daemon (update-keys call keyword)))))
        pending (concat (waiting "approval.list" approve!) (waiting "question.list" answer!))]
    (loop [after after]
      (when (< after last-event)
        (when-let [events (seq (call! daemon "event.list" {:session_id session-id :after after :limit 500}))]
          (doseq [event events :let [{:keys [type data] :as event} (event-map event)]]
            (when (= type "turn.started") (say "\n> " (:text data)))
            (show event))
          (recur (get (last events) "seq")))))
    (when (if (seq pending)
            (every? true? (mapv #(%) pending))
            (= "running" (get turn "status")))
      (watch! daemon session-id show last-event))
    (loop []
      (binding [*out* *err*] (print "\n> ") (flush))
      (let [line (read-line)]
        (when-not (or (nil? line) (= "/exit" (str/trim line)))
          (when-not (str/blank? line)
            (try
              (watch! daemon session-id show
                      (get (call! daemon "session.send" {:session_id session-id :text line}) "after"))
              (catch clojure.lang.ExceptionInfo e (say (ex-message e)))))
          (recur))))
    0))
