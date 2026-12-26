(ns syzygy.server-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [syzygy.attach :as attach]
            [syzygy.daemon :as daemon]
            [syzygy.runtime :as runtime]
            [syzygy.server :as server]
            [syzygy.store :as store]
            [syzygy.support :as s]
            [syzygy.util :as util])
  (:import [java.net Socket URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.util.concurrent Semaphore]))

(use-fixtures :each s/temp-home)

(defn- with-server [ctx f]
  (let [ctx (assoc ctx :approve runtime/defer-all :workers (Semaphore. 4) :resuming (atom #{}))
        owner (util/random-hex 32)
        {:keys [port stop]} (server/start! ctx {:port 0 :owner-token owner :start-work #(do (future (%)) true)})]
    (try (f ctx (fn [token] {"port" port "token" token}) owner) (finally (stop)))))

(defn- status [{:strs [port token]} path headers]
  (let [request (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port path)))]
    (when token (.header request "Authorization" (str "Bearer " token)))
    (doseq [[k v] headers] (.header request k v))
    (.POST request (HttpRequest$BodyPublishers/ofString "{\"method\":\"session.list\"}"))
    (.statusCode (.send (HttpClient/newHttpClient) (.build request) (HttpResponse$BodyHandlers/ofString)))))

(deftest only-authorized-local-clients-get-in
  (with-server (s/ctx)
    (fn [{:keys [db]} as owner]
      (is (= 200 (status (as owner) "/rpc" {})))
      (is (= 401 (status (as nil) "/rpc" {}) (status (as (util/random-hex 32)) "/rpc" {})))
      (is (= 403 (status (as owner) "/rpc" {"Origin" "https://example.com"})))
      (testing "a DNS name that points to this computer"
        (with-open [socket (Socket. "127.0.0.1" (int (get (as owner) "port")))]
          (.write (.getOutputStream socket)
                  (.getBytes (str "GET /events HTTP/1.1\r\nHost: evil.test\r\nAuthorization: Bearer " owner "\r\n\r\n")))
          (is (str/includes? (.readLine (clojure.java.io/reader (.getInputStream socket))) "403"))))
      (let [{:keys [id token]} (server/add-client! db "phone" "read")
            session (s/session! {:db db})]
        (is (= 1 (count (attach/call! (as token) "session.list" {}))))
        (is (thrown-with-msg? Exception #"may only read"
                              (attach/call! (as token) "session.send" {:session_id session :text "hi"})))
        (is (not (str/includes? (pr-str (server/clients db)) token)))
        (server/remove-client! db id)
        (is (= 401 (status (as token) "/rpc" {})))))))

(deftest a-client-continues-a-session-and-replays-missed-events
  (let [ctx (s/ctx :complete (s/scripted (atom []) (s/final "from the terminal")
                                         (s/calls "shell" {"command" "echo hi"}) (s/final "from the phone")))
        id (s/session! ctx)]
    (s/turn! ctx id "start")
    (with-server ctx
      (fn [{:keys [db] :as ctx} as _]
        (let [phone (as (:token (server/add-client! db "phone" "control")))
              collect (fn [after last-type]
                        (let [events (atom [])]
                          (attach/follow! phone id after #(do (swap! events conj %) (when (= last-type (get % "type")) :stop)))
                          @events))
              before (get (attach/call! phone "session.get" {:session_id id}) "last-event")]
          (is (get (attach/call! phone "session.send" {:session_id id :text "continue"}) "accepted"))
          (let [first-part (collect before "turn.suspended")
                [{:strs [id args]}] (attach/call! phone "approval.list" {})]
            (is (= {"command" "echo hi"} args))
            (attach/call! phone "approval.resolve" {:id id :decision "approve"})
            (daemon/tick! ctx)
            (let [missed (collect (get (last first-part) "seq") "turn.finished")]
              (is (= "from the phone" (get-in (last missed) ["data" "text"])))
              (testing "in order, without gaps or repeats"
                (is (= (map #(get % "seq") (concat first-part missed))
                       (map :seq (store/events-after db (get (first missed) "session-id") before 1000))))))))))))

(deftest unknown-methods-and-bad-input-are-reported
  (let [ctx (s/ctx), client {:name "x" :scope "control"}
        error #(get-in (server/handle-rpc ctx client {"id" 1 "method" %1 "params" %2}) [:error :code])]
    (is (= -32601 (error "nope" {})))
    (is (= -32000 (error "session.get" {"session_id" "s_x"})))
    (is (= -32000 (error "session.create" {"provider" "claude" "workspace" "/no/such"})))
    (is (= -32000 (error "approval.resolve" {"id" "c_x" "decision" "maybe"})))))
