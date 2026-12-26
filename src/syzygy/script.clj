(ns syzygy.script
  "Runs skill scripts in a separate JVM with a small heap, no environment variables and a time limit.
  Interpreting them in this process would leave no way to stop a loop or cap its memory."
  (:require [clojure.java.io :as io]
            [clojure.java.process :as process]
            [clojure.string :as str]
            [syzygy.cancel :as cancel]
            [syzygy.home :as home]
            [syzygy.process :refer [kill-tree!]]
            [syzygy.util :as util])
  (:import [java.io BufferedReader InputStreamReader OutputStreamWriter Writer]
           [java.nio.charset StandardCharsets]))

(def time-limit-ms 30000)
(def ^:private max-calls 50)

(defn- argv []
  [(str (io/file (System/getProperty "java.home") "bin" "java"))
   "-Xmx128m" "-Xss2m" "-XX:+UseSerialGC" "-XX:TieredStopAtLevel=1"
   "-Dfile.encoding=UTF-8" "-Dstdout.encoding=UTF-8" "-Dstdin.encoding=UTF-8"
   "-cp" (str/join java.io.File/pathSeparator
                   (map #(.getAbsolutePath (io/file %))
                        (str/split (System/getProperty "java.class.path")
                                   (re-pattern java.io.File/pathSeparator))))
   "clojure.main" "-m" "syzygy.script-host"])

(defn run-script!
  "Evaluate code with input bound to `input`. call-tool gets a name and arguments and returns
  {:status :result}. Time spent in tools, including approval, does not count toward the limit."
  [{:keys [code input call-tool limit-ms] token :cancel :or {limit-ms time-limit-ms}}]
  (let [^Process child (apply process/start {:clear-env true :env {} :dir (home/dir "empty") :err :discard} (argv))
        reader (BufferedReader. (InputStreamReader. (.getInputStream child) StandardCharsets/UTF_8))
        ^Writer writer (OutputStreamWriter. (.getOutputStream child) StandardCharsets/UTF_8)
        send! (fn [message] (.write writer (str (util/to-json message) "\n")) (.flush writer))
        release (cancel/on-cancel! token #(kill-tree! child))]
    (try
      (send! {:code code :input input})
      (loop [remaining limit-ms, calls 0]
        (let [start (util/now)
              line (deref (future (try (.readLine reader) (catch java.io.IOException _ nil))) remaining ::timeout)
              remaining (- remaining (- (util/now) start))]
          (cond
            (cancel/cancelled? token) (util/fail! "Cancelled")
            (= line ::timeout) (util/fail! (str "The script ran longer than " (quot limit-ms 1000) " seconds"))
            (nil? line) (util/fail! "The script stopped unexpectedly. It may have run out of memory.")
            :else
            (let [{:strs [type name args value message out]} (util/from-json line)
                  with-output #(str % (when-not (str/blank? out) (str "\nprinted:\n" (str/trim-newline out))))]
              (case type
                "call" (do (when (>= calls max-calls)
                             (util/fail! (str "The script made more than " max-calls " tool calls")))
                           (send! (call-tool name args))
                           (recur remaining (inc calls)))
                "done" (with-output value)
                "error" (util/fail! (with-output message)))))))
      (finally
        (release)
        (kill-tree! child)))))
