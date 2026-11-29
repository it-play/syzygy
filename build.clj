(ns build
  (:require [clojure.tools.build.api :as b]))

(defn uber [_]
  (let [opts {:basis (b/create-basis {:project "deps.edn"})
              :class-dir "target/classes"}]
    (b/delete {:path (:class-dir opts)})
    ;; Loaded on demand, so the compiler does not reach them from syzygy.cli.
    (b/compile-clj (assoc opts :ns-compile '[syzygy.cli syzygy.commands syzygy.script-host]))
    (b/uber (assoc opts :uber-file "target/syzygy.jar" :main 'syzygy.cli
                   :manifest {"Enable-Native-Access" "ALL-UNNAMED"}))))
