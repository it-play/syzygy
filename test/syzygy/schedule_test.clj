(ns syzygy.schedule-test
  (:require [clojure.test :refer [are deftest is testing use-fixtures]]
            [syzygy.agent :as agent]
            [syzygy.daemon :as daemon]
            [syzygy.db :as db]
            [syzygy.runtime :as runtime]
            [syzygy.schedule :as schedule]
            [syzygy.store :as store]
            [syzygy.support :as s]
            [syzygy.util :as util])
  (:import [java.time LocalDateTime ZoneId]
           [java.util.concurrent Semaphore]))

(use-fixtures :each s/temp-home)

(defn- at [text zone] (.toEpochMilli (.toInstant (.atZone (LocalDateTime/parse text) (ZoneId/of zone)))))

(defn- following [expression zone after]
  (let [zone-id (ZoneId/of zone), after (at after zone)
        spec (util/from-json (util/to-json (schedule/parse expression zone-id after)))]
    (some-> (schedule/next-time spec zone-id after) (schedule/format-time zone) (subs 0 16))))

(deftest next-occurrences
  (are [expression zone after expected] (= expected (following expression zone after))
    "0 9 * * *" "Asia/Seoul" "2026-12-26T08:59" "2026-12-26 09:00"
    "0 9 * * *" "Asia/Seoul" "2026-12-26T09:00" "2026-12-27 09:00"
    "0 9 * * mon-fri" "Asia/Seoul" "2026-12-25T10:00" "2026-12-28 09:00"
    "*/15 8-9 * * *" "UTC" "2026-01-01T08:50" "2026-01-01 09:00"
    "0 0 29 2 *" "UTC" "2026-01-01T00:00" "2028-02-29 00:00"
    "0 0 1 * 7" "UTC" "2026-12-02T00:00" "2026-12-06 00:00"
    "0 0 31 2 *" "UTC" "2026-01-01T00:00" nil
    "in 30m" "UTC" "2026-01-01T00:00" "2026-01-01 00:30"
    "every 2h" "UTC" "2026-01-01T00:00" "2026-01-01 02:00"
    "at 2026-01-02 09:00" "UTC" "2026-01-01T00:00" "2026-01-02 09:00"
    "at 2025-01-02T09:00" "UTC" "2026-01-01T00:00" nil
    ;; 02:30 does not exist on this day and occurs twice on the other.
    "30 2 * * *" "America/New_York" "2026-03-08T00:00" "2026-03-08 03:30"
    "30 1 * * *" "America/New_York" "2026-11-01T01:30" "2026-11-02 01:30")
  (doseq [text ["" "every" "every 5s" "60 * * * *" "* * * *" "a b c d e" "in soon" "at noon"]]
    (is (thrown? clojure.lang.ExceptionInfo (schedule/parse text (ZoneId/of "UTC") 0)) text)))

(defn- daemon-ctx [& options]
  (assoc (apply s/ctx options) :approve runtime/defer-all :workers (Semaphore. 4) :resuming (atom #{})))

(defn- job! [{:keys [db]} & {:as options}]
  (schedule/create! db (merge {:prompt "report" :provider "claude" :workspace (s/workspace) :schedule "every 1h"} options)))

(defn- make-due! [{:keys [db]} ago] (db/exec! db "UPDATE jobs SET next_run_at = ?" (- (util/now) ago)))

(defn- runs [{:keys [db]} id] (schedule/runs db id 20))

(defn- settled [ctx id n]
  (s/wait-until #(let [found (runs ctx id)]
                   (when (and (= n (count found)) (not-any? (comp #{"queued" "running"} :status) found)) found))))

(deftest a-due-job-runs-once-even-across-restarts
  (let [count-calls (atom 0)
        ctx (daemon-ctx :complete (fn [_] (swap! count-calls inc) (s/final "the report")))
        id (job! ctx)]
    (make-due! ctx 1000)
    (daemon/tick! ctx)
    (daemon/tick! (assoc ctx :db (db/open!)))
    (is (= [["done" "the report"]] (map (juxt :status :result) (settled ctx id 1))))
    (daemon/tick! ctx)
    (is (= 1 @count-calls))
    (testing "recording the same occurrence again has no effect"
      (db/exec! (:db ctx) "UPDATE jobs SET next_run_at = ?" (:scheduled-for (first (runs ctx id))))
      (daemon/tick! ctx)
      (Thread/sleep 100)
      (is (= 1 (count (runs ctx id)) @count-calls)))))

(deftest a-run-that-was-cut-off-is-not-repeated
  (let [ctx (daemon-ctx), {:keys [db]} ctx, id (job! ctx)]
    (make-due! ctx 1000)
    (schedule/queue-due! db (util/now) 60000)
    (is (some? (schedule/claim-run! db (util/now))))
    (schedule/interrupt-runs! db)
    (daemon/tick! ctx)
    (is (= ["interrupted"] (map :status (settled ctx id 1))))))

(deftest downtime-leads-to-one-run-or-none
  (let [ctx (daemon-ctx), id (job! ctx)]
    (make-due! ctx (* 5 3600 1000))
    (schedule/queue-due! (:db ctx) (util/now) (* 2 3600 1000))
    (is (= [["queued" 5]] (map (juxt :status :skipped) (runs ctx id)))))
  (let [ctx (daemon-ctx), id (job! ctx :schedule "in 1m")]
    (make-due! ctx (* 5 3600 1000))
    (db/exec! (:db ctx) "UPDATE jobs SET schedule = json_set(schedule, '$.at', next_run_at)")
    (schedule/queue-due! (:db ctx) (util/now) 1000)
    (is (= ["missed"] (map :status (runs ctx id))))
    (is (= "finished" (:status (schedule/job (:db ctx) id))))))

(deftest unattended-approval-pauses-the-run
  (let [ctx (daemon-ctx :complete (s/scripted (atom []) (s/calls "shell" {"command" "echo made > made"}) (s/final "made it")))
        id (job! ctx)]
    (make-due! ctx 1000)
    (daemon/tick! ctx)
    (is (= ["awaiting"] (map :status (settled ctx id 1))))
    (is (not (.exists (clojure.java.io/file (s/workspace) "made"))))
    (daemon/tick! ctx)
    (agent/resolve-approval! ctx (:id (first (store/awaiting-calls (:db ctx)))) {:decision :approve :by "user"})
    (daemon/tick! ctx)
    (is (s/wait-until #(= ["done"] (map :status (runs ctx id)))))
    (is (= "made\n" (slurp (clojure.java.io/file (s/workspace) "made"))))))

(deftest cancelling-a-waiting-run-closes-it
  (let [ctx (daemon-ctx :complete (s/scripted (atom []) (s/calls "shell" {"command" "ls"})))
        id (job! ctx)]
    (make-due! ctx 1000)
    (daemon/tick! ctx)
    (let [[{:keys [session-id]}] (settled ctx id 1)] (is (agent/cancel-turn! ctx session-id)))
    (daemon/tick! ctx)
    (is (= ["cancelled"] (map :status (runs ctx id))))))

(deftest only-harmless-temporary-failures-are-retried
  (let [outcome (fn [retries & replies]
                  (let [ctx (daemon-ctx :complete (apply s/scripted (atom []) replies)
                                        :config (merge syzygy.home/default-config s/rules-only {:rules [{:tool "shell" :match "*" :action :allow}]}))
                        id (job! ctx :retries retries)]
                    (make-due! ctx 1000)
                    (daemon/tick! ctx)
                    (s/wait-until #(not-any? (comp #{"running"} :status) (runs ctx id)))
                    (map (juxt :attempt :status) (runs ctx id))))
        failure {:type :error :error :network :message "offline"}]
    (is (= [[2 "queued"] [1 "error"]] (outcome 1 failure)))
    (is (= [[1 "error"]] (outcome 0 failure)))
    (is (= [[1 "error"]] (outcome 1 {:type :error :error :auth :message "log in"})))
    (is (= [[1 "error"]] (outcome 1 (s/calls "shell" {"command" "true"}) failure)) "a command ran before the failure")
    (is (= [[2 "queued"] [1 "error"]] (outcome 1 (s/calls "current_time" {}) failure)))))

(deftest paused-and-cancelled-jobs-do-not-run
  (let [ctx (daemon-ctx), a (job! ctx), b (job! ctx)]
    (schedule/pause! (:db ctx) a)
    (schedule/cancel! (:db ctx) b)
    (make-due! ctx 1000)
    (daemon/tick! ctx)
    (is (empty? (concat (runs ctx a) (runs ctx b))))
    (schedule/resume! (:db ctx) a)
    (is (> (:next-run-at (schedule/job (:db ctx) a)) (util/now)))))
