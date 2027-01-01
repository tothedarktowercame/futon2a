(ns ants.a1.information-test
  (:require [ants.a1.information :as info]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.round :as round]
            [ants.a1.world :as world]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.belief :as belief]))

(def config (model/default-configuration))

(defn- local-record [counts prior]
  (let [result (lower/run config (world/start 24) counts prior 0)]
    (is (= :ok (:status result)))
    (:record result)))

(defn- all-policies [display]
  (mapcat :policies (:steps display)))

(defn- check-zero [interval]
  (is (= 0 (:lo interval) (:hi interval)))
  (is (= 0.0 (:display-midpoint interval))))

(deftest identical-likelihood-rows-have-no-state-information
  (let [counts (assoc (:lower (model/initial-counts config))
                      :a (vec (repeat 4 [8 1 1 1])) :d [24 1 1 1])
        record (local-record counts nil)
        display (info/display-record record)]
    (is (= :ok (:status display)))
    (is (every? pos? (get-in record [:step 0 :belief 0])))
    (is (= 0 (:stop record)))
    (doseq [policy (all-policies display)]
      (check-zero (:information policy))
      (doseq [prediction (:remaining policy)]
        (check-zero (:information prediction))))))

(deftest information-depends-on-uncertainty-in-the-predicted-state
  (let [counts (:lower (model/initial-counts config))]
    (testing "The loaded surface state is absorbing under both actions"
      (let [record (local-record counts [0 1 0 0])
            display (info/display-record record)]
        (is (= 0 (:stop record)))
        (is (= :ok (:status display)))
        (doseq [policy (all-policies display)]
          (is (= [1 2] (mapv :time (:remaining policy))))
          (check-zero (:information policy))
          (doseq [prediction (:remaining policy)]
            (check-zero (:information prediction))))))
    (testing "A mixed opening belief with discriminating rows"
      (let [record (local-record counts nil)
            display (info/display-record record)]
        (is (= :ok (:status display)))
        (doseq [{:keys [time policies]} (:steps display)
                [index policy] (map-indexed vector policies)
                {:keys [information] future :time} (:remaining policy)]
          (let [step (get-in record [:step time])
                model (assoc step :D (get-in step [:belief index]))
                states (belief/rollout-state model (subvec (:policy policy) time) (- future time))]
            (if (some #{1} states)
              (check-zero information)
              (is (pos? (:lo information))))))))))

(defn- check-interval [{:keys [lo hi display-midpoint]}]
  (is (every? #(or (integer? %) (ratio? %)) [lo hi]))
  (is (<= lo hi))
  (is (= (double (/ (+ lo hi) 2)) display-midpoint)))

(defn- check-display [record display]
  (is (= :ok (:status display)))
  (is (= [] (:findings display)))
  (is (= (range (inc (:stop record))) (map :time (:steps display))))
  (doseq [{:keys [time policies]} (:steps display)]
    (let [step (get-in record [:step time])]
      (is (= (:policy step) (mapv :policy policies)))
      (is (= (:G step) (mapv :G policies)))
      (doseq [{:keys [remaining information identity]} policies]
        (is (= (range (inc time) 3) (map :time remaining)))
        (check-interval information)
        (doseq [prediction remaining]
          (check-interval (:information prediction)))
        (doseq [bound [:lo :hi]]
          (is (= (bound information) (reduce + (map #(get-in % [:information bound]) remaining)))))
        (let [{:keys [risk-plus-ambiguity negative-log-preference-minus-information]} identity]
          (is (:overlap? identity))
          (is (<= (max (:lo risk-plus-ambiguity) (:lo negative-log-preference-minus-information))
                  (min (:hi risk-plus-ambiguity) (:hi negative-log-preference-minus-information)))))))))

(deftest two-rounds-with-and-without-display
  (let [plain (round/run-rounds config 24 2)]
    (is (= [:ok :ok] (mapv :status plain)))
    (loop [previous nil [expected & more] plain]
      (when expected
        (let [actual (if previous (round/run-round config previous) (first (round/run-rounds config 24 1)))
              records (conj (get-in actual [:records :lower]) (get-in actual [:records :upper]))]
          (is (= 4 (count records)))
          (doseq [record records]
            (check-display record (info/display-record record)))
          (is (= (dissoc expected :timings) (dissoc actual :timings)))
          (is (= (mapv :action (:events expected)) (mapv :action (:events actual))))
          (recur actual more))))))

(deftest disjoint-intervals-are-reported
  (let [record (local-record (:lower (model/initial-counts config)) nil)
        altered (assoc-in record [:step 0 :risk 1 :engine-interval] {:lo 100 :hi 100})
        display (info/display-record altered)]
    (is (= :finding (:status display)))
    (is (= [{:time 0 :policy [0 1] :reason :disjoint-enclosures}] (:findings display)))
    (is (false? (get-in display [:steps 0 :policies 1 :identity :overlap?])))))
