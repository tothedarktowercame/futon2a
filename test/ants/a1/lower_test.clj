(ns ants.a1.lower-test
  (:require [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.world :as world]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.trial :as trial]))

(def counts (:lower model/initial-counts))
(def handed [36/88 15/88 22/88 15/88])

(defn- check-prefix [start reading result stop]
  (let [{:keys [record events verdict estimate cues]} result]
    (is (= :ok (:status result)))
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= verdict (trial/check-record record)))
    (is (= stop (:stop record) (:stop result) (:actions-taken result) (count events)))
    (is (= (inc stop) (count cues)))
    (is (= (+ reading stop 1) (:next-reading result)))
    (is (= estimate (get-in record [:smoothed 0])))
    (is (and (seq estimate) (= (- 1 (reduce max estimate)) (get-in record [:testValue stop]))))
    (is (= :first-state-uncertainty (:testStatistic record)))
    (is (= 1/8 (:testBound record)))
    (is (every? #(> % 1/8) (take stop (:testValue record))))
    (is (nil? (get-in record [:step stop :action])))
    (doseq [field [:step :rcv :smoothed :testValue]]
      (is (every? nil? (drop (inc stop) (field record)))))
    (is (= (:world result)
           (reduce (fn [w event] (first (world/act w (:action event)))) start events)))))

(deftest a-crossing-at-zero-suppresses-the-pending-action
  (let [start (world/start 42)
        prior [1 0 0 0]
        result (lower/run start counts prior 0)
        record (:record result)]
    (check-prefix start 0 result 0)
    (is (= :stopped-by-test (:stop-reason result)))
    (is (= :selected (get-in result [:state :action :status])))
    (is (= [0] (:cues result)))
    (is (= prior (:dHanded record) (get-in record [:step 0 :D]) (:estimate result)))
    (is (= (:d counts) (:dBefore record)))
    (is (= start (:world result)))
    ;; One cue, no actions. Retain the old counts, then add only the
    ;; opening estimate, cue and posterior at the stop (learnSoftUpTo).
    (let [retained #(mapv (fn [x] (* 255/256 x)) %)
          posterior (get-in record [:step 0 :posterior])
          expected {:a (update-in (mapv retained (:a counts)) [0 0] + 1/4)
                    :c (update (retained (:c counts)) 0 + 1/16)
                    :d (mapv + (retained (:d counts)) prior)
                    :e (mapv + (retained (:e counts)) (mapv #(* 1/4 %) posterior))}]
      (is (= expected (:counts result)))
      (is (not= expected (:counts (lower/run start counts 0)))))))

(deftest first-crossing-after-one-action
  (let [start (world/start 24)
        readings (atom [])
        sense world/sense
        result (with-redefs [world/sense (fn [w i]
                                           (swap! readings conj i)
                                           (sense w i))]
                 (lower/run start counts handed 0))]
    (check-prefix start 0 result 1)
    (is (= [0 1] @readings))
    (is (= [0 0] (:cues result)))
    (is (= [:picked-up] (mapv :effect (:events result))))
    (is (= :stopped-by-test (:stop-reason result)))
    (is (<= (get-in result [:record :testValue 1]) 1/8))
    (is (= 7 (get-in result [:world :stock])))
    (is (true? (get-in result [:world :cargo])))
    (is (= handed (get-in result [:record :dHanded])))
    (is (= [13/85] (take 1 (get-in result [:record :testValue]))))))

(deftest horizon-and-replay
  (let [start (world/start 0)
        result (lower/run start counts 0)
        record (:record result)]
    (check-prefix start 0 result 2)
    (is (= :stopped-at-horizon (:stop-reason result)))
    (is (= [0 1 1] (:cues result)))
    (is (= [:picked-up :already-carrying] (mapv :effect (:events result))))
    (is (nil? (:dHanded record)))
    (is (= [1/4 1/4 1/4 1/4] (get-in record [:step 0 :D])))
    (is (> (get-in record [:testValue 2]) 1/8))
    (is (< (- 1 (reduce max (get-in record [:step 2 :stateEstimate]))) 1/8))
    (is (= result (lower/run (world/start 0) counts nil 0)))
    (let [offset (lower/run (world/start 0) counts [1 0 0 0] 17)]
      (is (= 18 (:next-reading offset)))
      (is (= [(world/sense start 17)] (:cues offset))))))

(deftest a-certain-current-state-does-not-settle-the-first-state
  ;; Diagnostic only. Work merges both possible opening states into the
  ;; same loaded state, and the habit supports only the work-work policy.
  (let [input model/input
        start (world/start 0)
        result (with-redefs [model/input (fn [level counts]
                                           (assoc-in (input level counts) [:B 1 0] [0 1 0 0]))]
                 (lower/run start (assoc counts :e [0 0 0 1]) [1/4 3/4 0 0] 0))]
    (is (= :ok (:status result)) (str (:reason result)))
    (check-prefix start 0 result 2)
    (is (= [0 1 0 0] (get-in result [:record :step 1 :stateEstimate])))
    (is (= [8/11 3/11 0 0] (:estimate result)))
    (is (= [3/11 3/11 3/11] (get-in result [:record :testValue])))))

(deftest refusals-do-not-publish-a-move
  (let [start (world/start 0)
        finish trial/finish
        altered (with-redefs [trial/finish (fn [state]
                                            (update-in (finish state) [:record :testValue 0] inc))]
                  (lower/run start counts 0))]
    (is (= :refused (:status altered)))
    (is (= :invalid-run-verdict (:reason altered)))
    (is (= :invalid (get-in altered [:verdict :run])))
    (is (identical? start (:world altered)))
    (is (nil? (:counts altered)))
    (testing "a tied choice gives no move"
      (let [step trial/step
            tied (with-redefs [trial/step (fn [& args]
                                            (assoc-in (apply step args) [:state :action]
                                                      {:status :selected-tied :actions [0 1]}))]
                   (lower/run start counts 0))]
        (is (= :indeterminate (:status tied)))
        (is (= :tied-actions (:reason tied)))
        (is (identical? start (:world tied)))))))
