(ns syzygy.server-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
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

(deftest a-client-calls-a-skill-and-answers-a-question
  (let [requests (atom [])
        file (io/file (s/workspace) ".agents" "skills" "greet" "SKILL.md")
        ctx (s/ctx :complete (s/scripted requests (s/calls "ask_user" {"questions" [{"question" "Which color?" "options" [{"label" "Red"} {"label" "Blue"}]}]})
                                         (s/final "blue it is")))
        id (s/session! ctx)]
    (io/make-parents file)
    (spit file "---\nname: greet\ndescription: Greets\n---\n\nGREETING-7 $ARGUMENTS\n")
    (with-server ctx
      (fn [{:keys [db] :as ctx} as _]
        (let [phone (as (:token (server/add-client! db "phone" "control"))), viewer (as (:token (server/add-client! db "tv" "read")))
              wait-for (fn [type] (attach/follow! phone id 0 #(when (= type (get % "type")) :stop)))
              answers [{"status" "answered" "chosen" ["Blue"]}]]
          (is (= ["/greet"] (map #(get % "command") (attach/call! viewer "command.list" {:session_id id}))))
          (attach/call! phone "session.send" {:session_id id :text "/greet 태은"})
          (wait-for "turn.suspended")
          (is (str/includes? (last (:blocks (first @requests))) "GREETING-7 태은"))
          (is (empty? (attach/call! viewer "approval.list" {})))
          (let [[{call "id" questions "questions"}] (attach/call! viewer "question.list" {})]
            (is (= "Which color?" (get-in questions [0 "question"])))
            (is (thrown-with-msg? Exception #"may only read" (attach/call! viewer "question.answer" {:id call :answers answers})))
            (is (thrown? Exception (attach/call! phone "question.answer" {:id call :answers [{"status" "answered" "chosen" ["Green"]}]})))
            (is (get (attach/call! phone "question.answer" {:id call :answers answers}) "answered"))
            (is (thrown? Exception (attach/call! phone "question.answer" {:id call :answers answers}))))
          (daemon/tick! ctx)
          (wait-for "turn.finished")
          (is (str/includes? (last (:blocks (last @requests))) "Answer: Blue")))))))

(deftest unknown-methods-and-bad-input-are-reported
  (let [ctx (s/ctx), client {:name "x" :scope "control"}
        error #(get-in (server/handle-rpc ctx client {"id" 1 "method" %1 "params" %2}) [:error :code])]
    (is (= -32601 (error "nope" {})))
    (is (= -32000 (error "session.get" {"session_id" "s_x"})))
    (is (= -32000 (error "session.create" {"provider" "claude" "workspace" "/no/such"})))
    (is (= -32000 (error "approval.resolve" {"id" "c_x" "decision" "maybe"})))))
