(ns syzygy.mcp-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.mcp :as mcp]
            [syzygy.support :as s]
            [syzygy.tool :as tool]))

(use-fixtures :each s/temp-home)

(def ^:private command
  [(str (System/getProperty "java.home") "/bin/java") "-cp" (System/getProperty "java.class.path")
   "clojure.main" "-m" "syzygy.fake-mcp"])

(deftest server-tools-follow-the-same-rules
  (let [{:keys [tools warnings close]}
        (mcp/connect-all! {"fake" {:command command :dir (System/getProperty "user.dir")}
                           "missing" {:command ["/no/such/program"]}})
        ctx (s/ctx)
        run (fn [approve & replies]
              (let [ctx (-> (assoc ctx :approve approve :complete (apply s/scripted (atom []) (concat replies [(s/final "ok")])))
                            (update :tools into (tool/registry tools)))]
                (s/turn! ctx (s/session! ctx) "go")
                (select-keys (last (s/all-calls ctx)) [:status :result])))
        allow (constantly {:decision :approve}), deny (constantly {:decision :deny})]
    (try
      (is (= ["mcp__fake__echo" "mcp__fake__stop" "mcp__fake__bad"] (map :name tools)))
      (is (str/includes? (first warnings) "missing"))
      (is (str/includes? (:description (last tools)) "withheld"))
      (is (= {:status "done" :result "echo hi"} (run allow (s/calls "mcp__fake__echo" {"text" "hi"}))))
      (testing "the server's read-only claim does not skip approval"
        (is (= "denied" (:status (run deny (s/calls "mcp__fake__echo" {"text" "hi"}))))))
      (is (= "error" (:status (run allow (s/calls "mcp__fake__echo" {"text" 1})))))
      (testing "after the server stops, its tools fail and local tools still work"
        (is (= "error" (:status (run allow (s/calls "mcp__fake__stop" {})))))
        (is (str/includes? (:result (run allow (s/calls "mcp__fake__echo" {"text" "hi"}))) "not running"))
        (is (= "done" (:status (run allow (s/calls "current_time" {}))))))
      (finally (close)))))
