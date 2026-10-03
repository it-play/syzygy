(ns syzygy.cancel
  "Cancellation tokens. Cancelling a token also cancels every token derived from it.")

(defn cancelled? [token] (boolean (some-> token :state deref :cancelled?)))

(defn reason [token] (some-> token :state deref :reason))

(defn on-cancel!
  "Call f once when the token is cancelled, or now if it already is. Returns a function that removes f."
  [token f]
  (if-not token
    (fn [])
    (let [k (Object.)
          state (swap! (:state token)
                       #(if (:cancelled? %) % (assoc-in % [:hooks k] f)))]
      (when (:cancelled? state) (f))
      #(swap! (:state token) update :hooks dissoc k))))

(defn cancel! [token why]
  (let [[old _] (swap-vals! (:state token)
                            #(if (:cancelled? %) % {:cancelled? true :reason why :hooks {}}))]
    (doseq [f (vals (:hooks old))] (f))))

(defn token
  ([] {:state (atom {:cancelled? false :hooks {}})})
  ([parent]
   (let [child (token)]
     (assoc child :release (on-cancel! parent #(cancel! child (reason parent)))))))

(defn release!
  "Detach a finished child from its parent."
  [{:keys [release]}]
  (when release (release)))
