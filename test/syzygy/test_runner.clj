(ns syzygy.test-runner
  (:require [clojure.test :as test]))

(def namespaces
  '[syzygy.cli-test syzygy.provider-test syzygy.agent-test syzygy.policy-test
    syzygy.memory-test syzygy.script-test syzygy.schedule-test syzygy.mcp-test syzygy.model-test
    syzygy.server-test syzygy.discover-test syzygy.question-test syzygy.web-test
    syzygy.cleanup-test syzygy.commands-test syzygy.sandbox-test syzygy.autostart-test
    syzygy.connect-test syzygy.tui-test syzygy.install-test])

(defn -main
  "Run all test namespaces, or only the named ones."
  [& names]
  (let [selected (if (seq names) (map symbol names) namespaces)]
    (apply require selected)
    (let [result (apply test/run-tests selected)]
      (shutdown-agents)
      (System/exit (if (test/successful? result) 0 1)))))
