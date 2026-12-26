(ns syzygy.verify
  "Checks providers with short real requests. This uses the subscription, so it is a separate
  command and not part of the tests. Only versions, login methods, outcomes and sizes are stored."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [syzygy.db :as db]
            [syzygy.model :as model]
            [syzygy.provider :as provider]
            [syzygy.util :as util]))

(defn- check-reply [id]
  (let [{:keys [type text] :as reply}
        (model/complete! {:provider id :timeout-ms 120000
                          :system (str "You are being tested."
                                       (when (model/tools? id) " Reply with kind final and an empty calls list."))
                          :blocks ["Reply with the single word pong."]})]
    (assoc reply :ok (and (= type :final) (str/includes? (str/lower-case text) "pong")))))

(defn- check-tool-request [id]
  (let [{:keys [type calls] :as reply}
        (model/complete! {:provider id :timeout-ms 120000
                          :system "You are being tested. The only tool is current_time with arguments {\"zone\": string}. Use it by replying with kind tool_calls."
                          :blocks ["What time is it in Asia/Seoul?"]})]
    (assoc reply :ok (and (= type :tool-calls)
                          (= [{:name "current_time" :args {"zone" "Asia/Seoul"}}] calls)))))

(defn- check! [db id {:keys [version login]} feature f]
  (let [start (util/now)
        {:keys [ok error message usage]} (f id)
        duration (- (util/now) start)
        ;; Error messages from a CLI can name the account, so only their category is stored.
        error-type (when-not ok (name (or error :unexpected-reply)))]
    (db/insert! db :provider_checks
                {:provider id :version version :login login :feature feature :ok (if ok 1 0)
                 :error-type error-type :duration-ms duration :input-tokens (:input usage)
                 :output-tokens (:output usage) :checked-at start})
    (println (format "%-8s  %-9s  %-12s  %-6s  %5.1fs  %s tokens in%s" id (or version "-") feature
                     (if ok "OK" "FAILED") (/ duration 1000.0) (or (:input usage) "?")
                     (if ok "" (str "  " error-type (when message (str ": " (util/one-line message 200)))))))
    ok))

(defn run! [db ids]
  (let [results (for [id ids
                      :let [{:keys [state version message]} (provider/inspect id)
                            details {:version version :login (get-in provider/providers [id :account] "checked by CLI")}]]
                  (if (= state :error)
                    (do (println (format "%-8s  %s" id message)) false)
                    (and (check! db id details "reply" check-reply)
                         (or (not (model/tools? id)) (check! db id details "tool-request" check-tool-request)))))]
    (if (every? true? (doall results)) 0 1)))
