(ns syzygy.install-test
  "install.sh and bin/syzygy with a small archive in place of a real release."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.home :as home]
            [syzygy.process :as process]
            [syzygy.support :as s]
            [syzygy.util :as util]))

(use-fixtures :each s/temp-home)

(defn- file [& parts] (apply io/file s/*root* parts))
(defn- share [& parts] (apply file "user" ".local" "share" "syzygy" parts))
(defn- command [] (file "user" ".local" "bin" "syzygy"))

(defn- sh [argv & [env]]
  (let [{:keys [exit out err]} (process/run! (mapv str argv) {:dir (str s/*root*) :timeout-ms 30000
                                                              :env (merge {"HOME" (str (file "user")) "PATH" "/usr/bin:/bin:/usr/sbin:/sbin"
                                                                           "SYZYGY_DOWNLOAD_URL" (str "file://" (file "release"))} env)})]
    {:exit exit :text (str out err)}))

(def ^:private platform
  (delay (str (if (str/starts-with? (System/getProperty "os.name") "Mac") "macos" "linux") "-"
              (if (contains? #{"aarch64" "arm64"} (System/getProperty "os.arch")) "arm64" "x64"))))

(defn- release!
  "An archive whose Java is a script that prints the version, or sleeps when told to."
  [version]
  (let [dir (file "build" "syzygy"), java (io/file dir "runtime" "bin" "java"), launcher (io/file dir "bin" "syzygy")
        name (str "syzygy-" @platform ".tar.gz"), archive (file "release" name)]
    (run! io/make-parents [java launcher archive])
    (spit java (str "#!/bin/sh\n[ \"$3\" = wait ] && sleep 20\necho \"" version "\"\n[ \"$3\" = where ] && echo \"$SYZYGY_LAUNCHER\" \"$2\"\nexit 0\n"))
    (io/copy (io/file "bin" "syzygy") launcher)
    (run! #(.setExecutable % true) [java launcher])
    (is (zero? (:exit (sh ["tar" "-czf" archive "-C" (file "build") "syzygy"]))))
    (spit (file "release" "SHA256SUMS") (str (with-open [in (io/input-stream archive)] (.formatHex (java.util.HexFormat/of) (.digest (java.security.MessageDigest/getInstance "SHA-256") (.readAllBytes in))))
                                             "  " name "\n"))))

(defn- install [& args] (sh (into [(io/file (System/getProperty "user.dir") "install.sh")] args)))
(defn- versions [] (sort (.list (share "versions"))))

(deftest install-update-and-remove
  (io/make-parents (share "copilot" "keep"))
  (spit (share "copilot" "keep") "x")
  (release! "1.0.0")
  (let [{:keys [exit text]} (install)]
    (is (= 0 exit) text)
    (is (str/includes? text "is not on your PATH")))
  (is (= "1.0.0\n" (:text (sh [(command) "version"]))))
  (testing "the command keeps its name, whatever it points to"
    (is (= (str "1.0.0\n" (command) " " (share "versions" "1.0.0" "lib" "syzygy.jar") "\n") (:text (sh [(command) "where"])))))
  (testing "again, then a new version"
    (is (= 0 (:exit (install))))
    (is (= ["1.0.0"] (versions)))
    (release! "1.1.0")
    (is (= 0 (:exit (install))))
    (is (= "1.1.0\n" (:text (sh [(command) "version"]))))
    (is (= ["1.1.0"] (versions)) "nothing of the old version is left"))
  (is (= 0 (:exit (install "--uninstall"))))
  (is (not (.exists (command))))
  (is (= ["copilot"] (vec (.list (share)))) "other things in the folder stay")
  (is (= 1 (:exit (install "--uninstall")))))

(deftest a-damaged-download-changes-nothing
  (release! "1.0.0")
  (install)
  (release! "1.1.0")
  (spit (file "release" (str "syzygy-" @platform ".tar.gz")) "x" :append true)
  (let [{:keys [exit text]} (install)]
    (is (= 1 exit))
    (is (str/includes? text "checksum")))
  (testing "a program that does not start"
    (release! "../../x")
    (is (str/includes? (:text (install)) "no usable version")))
  (testing "a release without this platform"
    (spit (file "release" "SHA256SUMS") "")
    (is (= 1 (:exit (install)))))
  (is (= ["1.0.0"] (versions)))
  (is (= "1.0.0\n" (:text (sh [(command) "version"])))))

(deftest a-command-from-elsewhere-is-not-touched
  (release! "1.0.0")
  (io/make-parents (command))
  (spit (command) "mine")
  (doseq [args [[] ["--uninstall"]]]
    (is (str/includes? (:text (apply install args)) "does not come from this installer")))
  (is (= "mine" (slurp (command))))
  (is (not (.exists (share "versions")))))

(deftest a-running-version-stays-until-the-next-time
  (release! "1.0.0")
  (install)
  (let [running (future (sh [(command) "wait"]))]
    (try
      (is (s/wait-until #(str/includes? (:text (sh ["ps" "-Aww" "-o" "args="])) (str (share "versions" "1.0.0" "runtime")))))
      (is (str/includes? (:text (install "--uninstall")) "still running"))
      (release! "1.1.0")
      (is (str/includes? (:text (install)) "Version 1.0.0 is still running"))
      (is (= ["1.0.0" "1.1.0"] (versions)))
      (finally (sh ["pkill" "-f" (str (share "versions" "1.0.0" "runtime"))])))
    @running
    (install)
    (is (= ["1.1.0"] (versions)))))

(deftest a-login-item-has-to-go-first
  (release! "1.0.0")
  (install)
  (let [item (file "user" "Library" "LaunchAgents" "syzygy.daemon.plist")]
    (io/make-parents item)
    (spit item (str "<string>" (command) "</string>"))
    (is (str/includes? (:text (install "--uninstall")) "autostart off"))
    (is (.exists (command)))))

(deftest the-source-can-be-started-through-a-link
  (let [bin (file "bin"), source (.getCanonicalFile (io/file "."))]
    (.mkdirs bin)
    (spit (io/file bin "clojure") "#!/bin/sh\necho \"$PWD\" \"$SYZYGY_CWD\" \"$*\"\n")
    (.setExecutable (io/file bin "clojure") true)
    (is (zero? (:exit (sh ["ln" "-s" (io/file source "bin" "syzygy") (io/file bin "syzygy")]))))
    (is (= (str source " " s/*root* " -Srepro -M:run chat\n") (:text (sh [(io/file bin "syzygy") "chat"] {"PATH" (str bin ":/usr/bin:/bin")}))))))
