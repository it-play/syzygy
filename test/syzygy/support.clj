(ns syzygy.support
  "A temporary home directory and a scripted model for tests."
  (:require [clojure.java.io :as io]
            [syzygy.agent :as agent]
            [syzygy.cancel :as cancel]
            [syzygy.db :as db]
            [syzygy.home :as home]
            [syzygy.runtime :as runtime]
            [syzygy.store :as store]
            [syzygy.tool :as tool])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *root* nil)

(defn temp-home
  "Fixture: give each test its own home directory and workspace."
  [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "syzygy-test" (make-array FileAttribute 0))))
        previous (System/getProperty "syzygy.home")
        user (System/getProperty "user.home")]
    (System/setProperty "syzygy.home" (str (io/file root "home")))
    ;; The skills of whoever runs the tests must not matter.
    (System/setProperty "user.home" (str (io/file root "user")))
    (.mkdirs (io/file root "work"))
    (try
      (binding [*root* root] (f))
      (finally
        (System/setProperty "user.home" user)
        (if previous (System/setProperty "syzygy.home" previous) (System/clearProperty "syzygy.home"))
        (home/delete-tree! root)))))

(def rules-only
  "Settings for tests of the approval rules. Where a sandbox is wanted but missing, as on Linux,
  every command needs approval whatever the rules say."
  {:sandbox {:enabled false :network :none :write []}})

(defn workspace [] (io/file *root* "work"))

(defn final [text] {:type :final :text text :usage {:input 10 :output 2}})
(defn calls [& kvs]
  {:type :tool-calls :text "" :calls (mapv (fn [[name args]] {:name name :args args}) (partition 2 kvs))})

(defn scripted
  "A model that gives the replies in order. A reply can be a function of the request."
  [requests & replies]
  (let [left (atom replies)]
    (fn [request]
      (swap! requests conj request)
      (let [reply (first (first (swap-vals! left rest)))]
        (cond (nil? reply) (final "(script exhausted)")
              (fn? reply) (reply request)
              :else reply)))))

(defn ctx [& {:as overrides}]
  (merge {:db (db/open!) :config home/default-config :cancel (cancel/token) :background (atom [])
          :tools (tool/registry runtime/built-in-tools)
          :approve (fn [_] {:decision :approve})
          :complete (fn [_] (final "ok"))}
         overrides))

(defn session! [{:keys [db]} & {:as options}]
  (store/create-session! db (merge {:provider "claude" :workspace (workspace)} options)))

(defn turn! [ctx session-id text] (agent/run-turn! ctx session-id text))

(defn all-calls [{:keys [db]}]
  (db/query db "SELECT name, status, result, decided_by, risk FROM tool_calls ORDER BY created_at, rowid"))

(defn wait-until [f]
  (loop [tries 200]
    (or (f) (when (pos? tries) (Thread/sleep 25) (recur (dec tries))))))
