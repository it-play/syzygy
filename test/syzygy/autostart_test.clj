(ns syzygy.autostart-test
  "Uses a temporary directory in place of ~/Library/LaunchAgents."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.autostart :as autostart]
            [syzygy.daemon :as daemon]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.support :as s]))

(defn- own-directory [f]
  (with-redefs-fn {#'autostart/directory #(io/file s/*root* "LaunchAgents")
                   #'autostart/supported? (constantly true)}
    f))

(use-fixtures :each s/temp-home own-directory)

(defn- config-file [] (io/file (home/dir) "config.edn"))

(deftest switching-the-setting-keeps-the-rest-of-the-file
  (doseq [[before after] [[nil "{:daemon {:autostart true}}\n"]
                          ["{}" "{:daemon {:autostart true}}"]
                          ["{:mode :auto ; mine\n}" "{:daemon {:autostart true}\n :mode :auto ; mine\n}"]
                          ["{:daemon {:workers 2}}" "{:daemon {:autostart true :workers 2}}"]
                          ["; :autostart false\n{:mode :ask}" "; :autostart false\n{:daemon {:autostart true}\n :mode :ask}"]
                          ["{:daemon {:autostart false}} ; x" "{:daemon {:autostart true}} ; x"]]]
    (if before (spit (config-file) before) (io/delete-file (config-file) true))
    (autostart/set! true)
    (is (= after (slurp (config-file))))
    (autostart/set! false)
    (is (false? (get-in (home/config) [:daemon :autostart]))))
  (testing "a file it cannot edit safely is left alone"
    (let [text "{:daemon #_{} {:workers 1}}"]
      (spit (config-file) text)
      (is (thrown-with-msg? Exception #"Could not edit" (autostart/set! true)))
      (is (= text (slurp (config-file)))))))

(deftest the-launchd-file-follows-the-setting
  (let [file (autostart/agent-file)]
    (daemon/autostart! true)
    (let [text (slurp file)]
      (is (str/includes? text "<string>--at-login</string>"))
      (is (str/includes? text "<key>PATH</key>"))
      (is (str/includes? text (str "<string>" (home/root) "</string>")))
      (is (not (re-find #"API_KEY|TOKEN" text)))
      (when (.exists (io/file "/usr/bin/plutil"))
        (is (zero? (:exit (process/run! ["/usr/bin/plutil" "-lint" (str file)] {}))))))
    (daemon/autostart! false)
    (is (not (.exists file)))))

(deftest a-setting-turned-off-by-hand-is-respected-at-login
  (daemon/autostart! true)
  (spit (config-file) (pr-str {:daemon {:autostart false}}))
  (with-redefs-fn {#'daemon/serve! #(throw (Exception. "must not start"))}
    #(is (str/includes? (with-out-str (daemon/run-daemon! :at-login true)) "autostart is off")))
  (is (not (.exists (autostart/agent-file)))))

(deftest invalid-settings-are-errors
  (doseq [settings [{:daemon {:autostart "yes"}} {:daemon {:auto-start true}} {:sandbox {:network :some}}
                    {:sandbox {:enable true}} {:sandbox {:write "~/x"}}]]
    (spit (config-file) (pr-str settings))
    (is (thrown? clojure.lang.ExceptionInfo (home/config)) (pr-str settings)))
  (is (= {:enabled true :network :local :write []}
         (do (spit (config-file) (pr-str {:sandbox {:network :local}})) (:sandbox (home/config))))))
