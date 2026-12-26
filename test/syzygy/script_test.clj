(ns syzygy.script-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [syzygy.cancel :as cancel]
            [syzygy.script :as script]
            [syzygy.support :as s]))

(use-fixtures :each s/temp-home)

(defn- message [options]
  (try (script/run-script! (merge {:input {} :call-tool (constantly {:status "done" :result ""})} options))
       (catch Exception e (ex-message e))))

(deftest runaway-scripts-are-stopped
  (let [results (mapv #(future (message %))
                      [{:code "(loop [] (recur))" :limit-ms 4000}
                       {:code "(reduce conj [] (map str (range 100000000)))"}
                       {:code "(while true (tool/call \"x\"))"}
                       {:code "(map #(tool/call \"echo\" {:n %}) [1 2])"
                        :call-tool (fn [_ args] {:status "done" :result (str (get args "n"))})}])
        [endless hungry chatty lazy] (map deref results)]
    (is (re-find #"longer than 4 seconds" endless))
    (is (re-find #"(?i)memory|heap" hungry))
    (is (re-find #"more than 50 tool calls" chatty))
    (is (= "[\"1\",\"2\"]" lazy))))

(deftest cancelling-stops-a-script
  (let [token (cancel/token), result (future (message {:code "(loop [] (recur))" :cancel token}))]
    (Thread/sleep 300)
    (cancel/cancel! token :test)
    (is (= "Cancelled" (deref result 5000 nil)))))
