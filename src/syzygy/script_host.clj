(ns syzygy.script-host
  "Runs one skill script in its own process. See syzygy.script for the other end.

  SCI gives the script no Java classes, files, network or processes. Its only way out is tool/call,
  which sends the request to Syzygy and waits for the answer."
  (:require [clojure.data.json :as json]
            [sci.core :as sci])
  (:import [java.io BufferedReader StringWriter Writer]))

(defn- text [value] (json/write-str value :escape-unicode false :default-write-fn (fn [x out _] (.append ^Appendable out (json/write-str (str x))))))

(defn -main [& _]
  (let [in (BufferedReader. *in*)
        ^Writer out *out*
        send! (fn [message] (.write out (str (text message) "\n")) (.flush out))
        {:strs [code input]} (json/read-str (.readLine in))
        printed (StringWriter.)
        call (fn [name & [args]]
               (send! {:type "call" :name (str name) :args (or args {})})
               (let [{:strs [status result]} (json/read-str (.readLine in))]
                 (if (= status "done")
                   result
                   (throw (ex-info (str name " did not run: " result) {:status status})))))]
    (send!
     (try
       (sci/binding [sci/out printed]
         (let [value (sci/eval-string code {:namespaces {'tool {'call call}
                                                         'json {'read-str json/read-str
                                                                'write-str json/write-str}
                                                         'user {'input input}}})]
           ;; Realize lazy values while the script may still print and call tools.
           (let [value (if (string? value) value (text value))]
             {:type "done" :value value :out (str printed)})))
       (catch Throwable t {:type "error" :message (or (ex-message t) (str (class t))) :out (str printed)})))
    (System/exit 0)))
