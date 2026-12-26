(ns syzygy.sandbox-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.prompt :as prompt]
            [syzygy.sandbox :as sandbox]
            [syzygy.store :as store]
            [syzygy.support :as s])
  (:import [java.net InetAddress ServerSocket]))

(defn- own-temp-dir
  "The test directories lie in the temporary directory of the system, which is writable by default."
  [f]
  (let [temp (io/file s/*root* "tmp")]
    (.mkdirs temp)
    (with-redefs [sandbox/temp-dirs (constantly [temp])] (f))))

(use-fixtures :each s/temp-home own-temp-dir)

(defn- config [& {:as sandbox}] (update home/default-config :sandbox merge sandbox))
(def ^:private available? (= :on (sandbox/state home/default-config)))

(defn- run [config command]
  (process/run! (sandbox/wrap config (s/workspace) ["/bin/sh" "-c" command])
                {:env (into {} (System/getenv)) :dir (s/workspace) :timeout-ms 20000}))

(defn- works? [config command] (zero? (:exit (run config command))))

(when available?
  (deftest commands-stay-in-the-workspace
    (let [root s/*root*, denied (atom []), check #(when (works? (config) %) (swap! denied conj %))]
      (.mkdirs (io/file (s/workspace) ".git" "hooks"))
      (.mkdirs (io/file root "extra"))
      (spit (io/file (s/workspace) "AGENTS.md") "rules")
      (spit (io/file (home/dir) "daemon.json") "token")
      (is (works? (config) "mkdir -p a/b && echo x > a/b/c && mv a d && rm -r d && echo x > ../tmp/t && echo x > .git/index"))
      (doseq [command [(str "echo x > " root "/extra/f") (str "ln -s " root "/extra e && echo x > e/f")
                       "echo x > AGENTS.md" "echo x > agents.MD" "echo x > claude.md" "ln AGENTS.md l && echo x > l"
                       "echo x > .git/config" "echo x > .git/hooks/pre-commit" "mv .git g" "echo x > .git/commondir"
                       "mkdir -p sub/g && mv sub/g sub/.git" "echo x > .zshrc"
                       (str "cat " (home/root) "/daemon.json") (str "ls " (home/root))
                       "kill -0 $PPID" "/bin/ps"
                       "sandbox-exec -p '(version 1)(allow default)' true"]]
        (check command))
      (is (= [] @denied) "these commands must fail")
      (is (= "rules" (slurp (io/file (s/workspace) "AGENTS.md"))))
      (is (works? (config :write [(str root "/extra")]) (str "echo x > " root "/extra/f")))))

  (deftest network-access-follows-the-setting
    (with-open [server (ServerSocket. 0 5 (InetAddress/getLoopbackAddress))]
      (let [connect (str "/usr/bin/nc -z -w 2 127.0.0.1 " (.getLocalPort server))]
        (is (not (works? (config) connect)))
        (is (works? (config :network :local) connect))
        (is (works? (config :network :all) connect)))))

  (deftest commits-work-from-a-subdirectory
    (let [sub (io/file (s/workspace) "sub")]
      (.mkdirs sub)
      (process/run! ["git" "init" "-q" (str (s/workspace))] {})
      (is (zero? (:exit (process/run! (sandbox/wrap (config) sub ["/bin/sh" "-c" "echo x > f && git add f && git -c user.name=t -c user.email=t@t commit -qm x"])
                                      {:env (into {} (System/getenv)) :dir sub :timeout-ms 20000}))))
      (is (not (zero? (:exit (process/run! (sandbox/wrap (config) sub ["/bin/sh" "-c" "echo x > ../g || echo x > ../.git/config"])
                                           {:dir sub :timeout-ms 20000})))))))

  (deftest leaving-the-sandbox-is-decided-every-time
    (let [asked (atom []), target (io/file s/*root* "outside")
          command (str "echo x >> " target)
          go (fn [settings approve & replies]
               (let [ctx (s/ctx :approve #(do (swap! asked conj (:reason %)) (approve %))
                                :config (merge home/default-config {:rules [{:tool "shell" :match "*echo*" :action :allow}
                                                                            {:tool "shell" :action :allow}]} settings)
                                :complete (apply s/scripted (atom []) replies))]
                 (reset! asked [])
                 (s/turn! ctx (s/session! ctx) "go")
                 (mapv (juxt :status :result) (s/all-calls ctx))))
          approve (constantly {:decision :approve :scope :session})
          inside (s/calls "shell" {"command" command}), outside (s/calls "shell" {"command" command "outside_sandbox" true})]
      (testing "a blocked command says why"
        (let [[[status result]] (go {} approve inside (s/final "ok"))]
          (is (= ["done" [] false] [status @asked (.exists target)]))
          (is (str/includes? result "sandbox may have caused"))))
      (testing "a network failure hidden by a pipeline"
        (let [[_ result] (last (go {} approve (s/calls "shell" {"command" "curl -sI https://example.com | head -1; echo"}) (s/final "ok")))]
          (is (str/includes? result "exit 0"))
          (is (str/includes? result "no network access"))))
      (testing "neither a rule nor an earlier approval lifts the question"
        (go {} approve outside outside (s/final "ok"))
        (is (= 2 (count @asked)))
        (is (every? #(str/includes? % "outside the sandbox") @asked))
        (is (= "x\nx\n" (slurp target))))
      (testing "nobody there to decide"
        (is (= "denied" (first (last (go {} (constantly {:decision :unattended}) outside (s/final "ok"))))))
        (is (= "x\nx\n" (slurp target))))
      (testing "a rule can still forbid it"
        (go {:rules [{:tool "shell" :match "*echo*" :action :deny}]} approve outside (s/final "ok"))
        (is (= [] @asked)))
      (testing "switched off, the usual rules apply"
        (go {:sandbox {:enabled false}} approve inside (s/final "ok"))
        (is (= [[] "x\nx\nx\n"] [@asked (slurp target)]))))))

(deftest without-a-sandbox-every-command-needs-approval
  (with-redefs [sandbox/state (constantly :missing)]
    (let [asked (atom 0)
          ctx (s/ctx :approve (fn [_] (swap! asked inc) {:decision :approve})
                     :config (assoc home/default-config :rules [{:tool "shell" :match "true" :action :allow}])
                     :complete (s/scripted (atom []) (s/calls "shell" {"command" "true"}) (s/final "ok")))]
      (s/turn! ctx (s/session! ctx) "go")
      (is (= 1 @asked)))))

(deftest the-model-is-told-about-the-sandbox
  (let [ctx (s/ctx), session (store/session (:db ctx) (s/session! ctx))
        text #(:text (prompt/build (assoc ctx :config (config :network %1 :enabled %2)) session))]
    (when available?
      (is (str/includes? (text :none true) "no network access"))
      (is (str/includes? (text :all true) "can use the network")))
    (is (not (str/includes? (text :none false) "run in a sandbox")))))
