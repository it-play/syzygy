(ns syzygy.connect
  "Sets up a provider once Syzygy is installed. Syzygy reaches models only through the official CLI
  of a provider. This finds that CLI, offers to run its official installer, starts its login and
  makes the provider the default. Nothing is installed without a yes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.provider :as provider]
            [syzygy.util :as util]))

(def ^:private installers
  ;; Each one puts the program into ~/.local/bin.
  {"claude"  {:url "https://claude.ai/install.sh" :shell "bash"}
   "codex"   {:url "https://chatgpt.com/codex/install.sh" :shell "sh"}
   "copilot" {:url "https://gh.io/copilot-install" :shell "bash"}})

(defn- say [& text] (println (str/join text)))

(defn- ask [question] (print question) (flush) (some-> (read-line) str/trim))

(def plain
  "How to ask on a simple terminal. syzygy.tui has its own versions."
  {:yes? (fn [question] (contains? #{"y" "yes"} (some-> (ask (str question " [y/N] ")) str/lower-case)))
   ;; Returns the index of the chosen option or nil.
   :choose (fn [title options]
             (say title)
             (doseq [[n {:keys [label description]}] (map-indexed vector options)] (say (format "  %d) %-15s  %s" (inc n) label (or description ""))))
             (let [n (some-> (ask "Number: ") parse-long)] (when (and n (<= 1 n (count options))) (dec n))))
   :waiting (fn [_ f] (f))
   ;; Lets another program use the terminal.
   :hand-over (fn [f] (f))})

(defn- install! [id]
  (let [{:keys [url shell]} (installers id), env (provider/provider-env (System/getenv))]
    (home/with-temp-dir
     (fn [dir]
       ;; Saved first, so that half a script never runs.
       (let [script (str (io/file dir "install.sh"))
             run (fn [& argv] (try (process/interactive! (vec argv) env)
                                   (catch java.io.IOException _ (util/fail! (str "Cannot start " (first argv))))))]
         (when-not (zero? (run "curl" "--proto" "=https" "-fsSL" "-o" script url)) (util/fail! (str "Could not download " url)))
         (when-not (zero? (run shell script)) (util/fail! "The installer reported a problem")))))))

(defn- ensure-installed [ui id {:keys [problem version] :as status}]
  (let [{:keys [name]} (provider/providers id), {:keys [url shell]} (installers id)]
    (cond
      (not (contains? #{:missing :outdated} problem)) status

      (do (say name (if version (str " " version " is too old.") " is not installed.")
               "\nIts official installer puts it into ~/.local/bin: curl -fsSL " url " | " shell)
          ((:yes? ui) "Run this installer now?"))
      (do ((:hand-over ui) #(install! id))
          (let [{:keys [problem] :as status} (provider/inspect id)]
            (case problem
              :missing (util/fail! (str name " is installed, but " id " was not found on the PATH or in ~/.local/bin"))
              :outdated (util/fail! (str "Another, older " id " comes first on the PATH. Remove it, or set SYZYGY_" (str/upper-case id) "_BIN"))
              status)))

      :else (util/fail! (str "Nothing was installed. Install " name " in any way you like, then run: syzygy connect " id)))))

(defn- ensure-login [ui id {:keys [state problem] :as status}]
  (let [{:keys [name account]} (provider/providers id)
        login #(do (when-not (zero? ((:hand-over ui) (fn [] (provider/login! id)))) (util/fail! "The login was not completed")) (provider/inspect id))]
    (cond (= :login problem) (do (say name " opens its own login. Use your " account " account.") (login))
          ;; Copilot cannot tell whether it is signed in.
          (and (= :unchecked state) ((:yes? ui) (str "Sign in to " name " now? Not needed if you already use it here."))) (login)
          :else status)))

(defn- make-default! [ui id]
  (let [{current :provider} (home/config)]
    (when (or (nil? current)
              (and (not= current id) ((:yes? ui) (str "Use " id " by default instead of " current "?"))))
      (home/set-setting! :provider id)
      (say id " is now the default provider."))))

(defn- choose [ui]
  (let [ids (vec (keys provider/providers))
        statuses ((:waiting ui) "Looking for your accounts" #(doall (pmap provider/inspect ids)))
        chosen ((:choose ui) "Which AI do you want to use? Syzygy works with an account that you already have."
                             (for [[id status] (map vector ids statuses) :let [{:keys [name account]} (provider/providers id)]]
                               {:label name :description (str account " account. " (when (= id "copilot") "Text only, no tools. ") (:message status))}))]
    (if chosen (nth ids chosen) (util/fail! (str "Choose a provider: syzygy connect " (str/join "|" ids))))))

(defn setup!
  "Set up the provider, or ask which one. Returns its name."
  [id & [ui]]
  (when-not (or (nil? id) (contains? provider/providers id))
    (util/fail! (str "Choose a provider: " (str/join ", " (keys provider/providers)))))
  (let [ui (or ui plain), id (or id (choose ui)), inspect #((:waiting ui) (str "Checking " (:name (provider/providers id))) (fn [] (provider/inspect id)))
        {:keys [state message version]} (->> (inspect) (ensure-installed ui id) (ensure-login ui id))]
    (when (= :error state) (util/fail! message))
    (make-default! ui id)
    (say (:name (provider/providers id)) " " version " is ready.")
    id))

(defn connect!
  "The same as a command. Returns the exit code."
  [id]
  (let [id (setup! id)]
    (say "Start with: syzygy" (when-not (= id (:provider (home/config))) (str " " id)))
    0))
