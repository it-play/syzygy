(ns build
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.build.api :as b]))

(def ^:private classes "target/classes")

(defn uber
  "target/syzygy.jar. It needs Java 21 or later."
  [{:keys [version exclude]}]
  (let [opts {:basis (b/create-basis {:project "deps.edn"}) :class-dir classes}]
    (b/delete {:path classes})
    (when version (b/write-file {:path (str classes "/syzygy/version.txt") :string version}))
    ;; Loaded on demand, so the compiler does not reach them from syzygy.cli.
    (b/compile-clj (assoc opts :ns-compile '[syzygy.cli syzygy.commands syzygy.connect syzygy.script-host]))
    (b/uber (assoc opts :uber-file "target/syzygy.jar" :main 'syzygy.cli :exclude exclude
                   :manifest {"Enable-Native-Access" "ALL-UNNAMED"}))))

(def ^:private modules
  ;; jdk.charsets is for web pages in EUC-KR and the like, jdk.unsupported for signals.
  ["java.logging" "java.management" "java.naming" "java.net.http" "java.sql" "java.xml"
   "jdk.charsets" "jdk.httpserver" "jdk.unsupported"])

(defn- execute! [& args]
  ;; Without the variable macOS adds files with its own metadata to archives.
  (let [{:keys [exit]} (b/process {:command-args (map str args) :env {"COPYFILE_DISABLE" "1"}})]
    (when-not (zero? exit) (throw (ex-info (str (first args) " failed") {:exit exit})))))

(defn release
  "target/syzygy-PLATFORM.tar.gz for the machine that builds it. It includes Java, so it needs
  nothing else. install.sh knows the names."
  [{:keys [version]}]
  (when-not (and (string? version) (re-matches #"\d+\.\d+\.\d+(-[0-9A-Za-z.-]+)?" version))
    (throw (ex-info "Give a version, such as :version '\"0.1.0\"'" {})))
  (when (< (.feature (Runtime/version)) 25) (throw (ex-info "Build releases with Java 25 or later" {})))
  (let [mac? (str/starts-with? (System/getProperty "os.name") "Mac")
        arm? (contains? #{"aarch64" "arm64"} (System/getProperty "os.arch"))
        platform (str (if mac? "macos" "linux") "-" (if arm? "arm64" "x64"))
        native (str (if mac? "Mac" "Linux") "/" (if arm? "aarch64" "x86_64"))
        dir "target/release/syzygy"]
    (b/delete {:path "target/release"})
    (uber {:version version :exclude [(str "org/sqlite/native/(?!" native "/).*")]})
    (b/copy-file {:src "target/syzygy.jar" :target (str dir "/lib/syzygy.jar")})
    (b/copy-file {:src "bin/syzygy" :target (str dir "/bin/syzygy")})
    (b/copy-file {:src "LICENSE" :target (str dir "/LICENSE")})
    (.setExecutable (io/file dir "bin" "syzygy") true false)
    (execute! (io/file (System/getProperty "java.home") "bin" "jlink") "--add-modules" (str/join "," modules)
          "--strip-debug" "--no-header-files" "--no-man-pages" "--compress" "zip-6" "--generate-cds-archive"
          "--output" (str dir "/runtime"))
    (execute! "tar" "-czf" (str "target/syzygy-" platform ".tar.gz") "-C" "target/release" "syzygy")))
