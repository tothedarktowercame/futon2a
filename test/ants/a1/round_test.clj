(ns ants.a1.round-test
  (:require [ants.a1.link :as link]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.round :as round]
            [ants.a1.world :as world]
            [clojure.test :refer [deftest is]]
            [futon2.aif.generic.trial :as trial]))

(def config (model/default-configuration))

(defn- play [start]
  (round/run-round config start (:upper (model/initial-counts config)) (:lower (model/initial-counts config)) 0))

(defn- food [{:keys [stock store cargo]}]
  (+ stock store (if cargo 1 0)))

(defn- counts-before [record]
  {:a (get-in record [:wholeCounts :aBefore])
   :c (get-in record [:wholeCounts :cBefore])
   :d (:dBefore record) :e (:eBefore record)})

(defn- counts-after [record]
  (letfn [(up [x]
            (if (vector? x)
              (mapv up x)
              (let [scaled (* 256 x)]
                (if (integer? scaled) x (/ (inc (quot scaled 1)) 256)))))]
    (update-vals {:a (get-in record [:wholeCounts :aAfter])
                  :c (get-in record [:wholeCounts :cAfter])
                  :d (:dAfter record) :e (:eAfter record)} up)))

(deftest one-upper-round-with-three-local-prefixes
  (let [start (world/start 24)
        calls (atom [])
        messages (atom [])
        run-local lower/run
        step-up link/step-up
        result (with-redefs [lower/run (fn [cfg world counts prior reading]
                                         (swap! calls conj [counts prior reading])
                                         (run-local cfg world counts prior reading))
                             link/step-up (fn [state message]
                                            (swap! messages conj message)
                                            (step-up state message))]
                 (play start))
        {:keys [records events counts priors receipts verdicts timings]} result
        {:keys [upper lower]} records
        readings (reductions + 0 (map #(inc (:stop %)) lower))]
    (is (= :ok (:status result)))
    (is (= 3 (count lower) (count priors) (count receipts) (count @calls) (count @messages)))
    (is (= 2 (:stop upper) (count (filter #(= :upper (:level %)) events))))
    (is (= (mapv :dHanded lower) priors (mapv second @calls)))
    (is (= (butlast readings) (map last @calls)))
    (is (= (last readings) (:next-reading result)))
    (is (= (mapv counts-before lower) (mapv first @calls)
           (into [(:lower (model/initial-counts config))] (map counts-after (butlast lower)))))
    (is (= {:upper (counts-after upper) :lower (counts-after (last lower))} counts))
    (is (= :ok (:status (link/check-handoffs priors upper))))
    (is (= receipts (:rcv upper)))
    (is (= 3 (count (:lower-ms timings))))
    (is (pos? (:round-ms timings)))
    (is (every? pos? (conj (:lower-ms timings) (:upper-ms timings))))
    (doseq [[record verdict] (map vector (conj lower upper)
                                  (conj (:lower verdicts) (:upper verdicts)))]
      (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
      (is (= verdict (trial/check-record record))))
    (doseq [[record receipt message] (map vector lower receipts @messages)]
      (is (= #{:status :estimate :verdict :record} (set (keys message))))
      (is (= {:smoothed (:smoothed record)} (:record message)))
      (is (= :soft (:kind receipt)))
      (is (= (get-in record [:smoothed 0]) (:xi receipt) (:l receipt)))
      (is (= :ok (:status (link/check-upward record receipt)))))
    (let [expected (for [turn (range 3)
                         [level step action] (concat
                                              (for [step (range (:stop (lower turn)))]
                                                [:lower step (get-in lower [turn :step step :action])])
                                              (when (< turn 2)
                                                [[:upper turn (get-in upper [:step turn :action])]]))]
                     [level turn step (get (if (= level :lower)
                                            world/lower-actions world/upper-actions) action)])]
      (is (= expected (map (juxt :level :turn :step :action) events))))
    (is (= (:world result)
           (reduce (fn [world event]
                     (let [[after replay] (world/act world (:action event))]
                       (is (= replay (dissoc event :level :turn :step)))
                       (is (= (food start) (food after)))
                       after))
                   start events)))
    (is (= (dissoc result :timings) (dissoc (play start) :timings)))))

(deftest failure-discards-the-partial-round
  (let [start (world/start 24)
        run-local lower/run
        step-up link/step-up
        failure {:status :refused :reason :planted}
        expected (assoc failure :world start :events [])]
    (is (= expected
           (with-redefs [lower/run (fn [cfg world counts prior reading]
                                    (if (zero? reading)
                                      (run-local cfg world counts prior reading)
                                      failure))]
             (play start))))
    (is (= expected
           (with-redefs [link/step-up (fn [state message]
                                       (if (zero? (:t state))
                                         (step-up state message)
                                         failure))]
             (play start))))
    (is (= {:status :indeterminate :reason :overlap :world start :events []}
           (with-redefs [link/step-up (fn [_ _] {:status :indeterminate :reason :overlap})]
             (play start))))))

(deftest a-divergent-trace-or-message-cannot-be-published
  (let [start (world/start 24)
        run-local lower/run
        finish link/finish-upper
        trace (with-redefs [lower/run (fn [& args]
                                       (update-in (apply run-local args) [:events 0 :pickup] not))]
                (play start))
        receipt (with-redefs [link/finish-upper (fn [state]
                                                 (update-in (finish state) [:record :rcv 0 :l 0] inc))]
                  (play start))]
    (is (= :event-mismatch (:reason trace)))
    (is (= :learning-vector-mismatch (:reason receipt)))
    (doseq [result [trace receipt]]
      (is (= :refused (:status result)))
      (is (= start (:world result)))
      (is (= [] (:events result))))))
