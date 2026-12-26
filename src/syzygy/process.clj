(ns syzygy.process
  (:refer-clojure :exclude [run!])
  (:require [clojure.java.process :as process]
            [syzygy.cancel :as cancel])
  (:import [java.io BufferedReader InputStream InputStreamReader IOException]
           [java.lang ProcessHandle]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent TimeUnit]))

(defn- start [argv env opts]
  (apply process/start (assoc opts :clear-env true :env env) argv))

(defn interactive! [argv env]
  (let [child (start argv env {:in :inherit :out :inherit :err :inherit})]
    (.waitFor ^Process child)))

(defn kill-tree! [^Process child]
  ;; List descendants first. They are reparented once the child is gone.
  (let [descendants (vec (iterator-seq (.iterator (.descendants child))))]
    (.destroyForcibly child)
    (doseq [handle descendants] (.destroyForcibly ^ProcessHandle handle))))

(defn- collector
  "Collect text, keeping the start and end when it exceeds limit. A nil limit keeps everything."
  [limit]
  (let [text (StringBuilder.)
        dropped (volatile! 0)
        head (quot (or limit 0) 2)
        trim! (fn []
                (let [cut (- (.length text) (long limit))]
                  (.delete text (int head) (int (+ head cut)))
                  (vswap! dropped + cut)))]
    {:add (fn [^chars buffer n]
            (locking text
              (.append text buffer 0 (int n))
              (when (and limit (> (.length text) (* 2 limit))) (trim!))))
     :result (fn []
               (locking text
                 (when (and limit (> (.length text) limit)) (trim!))
                 (when (pos? @dropped)
                   (.insert text (int head) (str "\n[... " @dropped " characters omitted ...]\n")))
                 (str text)))}))

(defn- drain [^InputStream in on-line {:keys [add]}]
  (let [reader (BufferedReader. (InputStreamReader. in StandardCharsets/UTF_8))]
    (if on-line
      (loop []
        (when-let [line (.readLine reader)] (on-line line) (recur)))
      (let [buffer (char-array 8192)]
        (loop []
          (let [n (.read reader buffer)]
            (when (pos? n) (add buffer n) (recur))))))))

(defn run!
  "Run argv and wait for it to exit, time out or be cancelled. The whole process tree is
  stopped in the last two cases. With on-line, stdout goes to that function line by line."
  [argv {:keys [env dir input timeout-ms on-line max-chars] token :cancel}]
  (let [^Process child (start argv env (if dir {:dir dir} {}))
        out (collector max-chars)
        err (collector max-chars)
        failure (promise)
        read-stream (fn [in on-line sink]
                      (future
                        (try
                          (drain in on-line sink)
                          (catch IOException _)
                          (catch Throwable t (deliver failure t) (kill-tree! child)))))
        readers [(read-stream (.getInputStream child) on-line out)
                 (read-stream (.getErrorStream child) nil err)]
        writer (future
                 (try
                   (with-open [stdin (.outputWriter child StandardCharsets/UTF_8)]
                     (when input (.write stdin ^String input)))
                   nil
                   (catch IOException e e)))
        release (cancel/on-cancel! token #(kill-tree! child))]
    (try
      (let [exited? (.waitFor child (or timeout-ms Long/MAX_VALUE) TimeUnit/MILLISECONDS)]
        (when-not exited? (kill-tree! child) (.waitFor child))
        ;; A background process can keep the pipes open after the command has exited.
        (doseq [reader readers] (deref reader (if on-line 10000 1000) nil))
        (when (realized? failure) (throw @failure))
        {:status (cond (not exited?) :timeout (cancel/cancelled? token) :cancelled :else :exited)
         :exit (.exitValue child)
         :out ((:result out))
         :err ((:result err))
         :input-error (deref writer 1000 nil)})
      (finally
        (release)
        (when (.isAlive child) (kill-tree! child))))))

(defn capture!
  "Run an argv vector directly. Drain both pipes while the child consumes stdin."
  [argv env input timeout-seconds & [options]]
  (let [{:keys [status exit out err input-error]}
        (run! argv (merge options {:env env :input input :timeout-ms (* 1000 timeout-seconds)}))]
    (cond
      (= :timeout status) {:exit 124 :out "" :err "The command timed out."}
      ;; A failed CLI may close stdin before reading any of the prompt.
      (and (zero? exit) input-error) (throw input-error)
      :else {:exit exit :out out :err err})))
