(ns ants.a1.link-test
  (:require [ants.a1.link :as link]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.world :as world]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.rollout-record :as rollout]
            [futon2.aif.generic.trial :as trial]))

(def upper (:upper model/initial-counts))

(defn- step [state cue]
  (let [result (trial/step 8 state (generic/received :said cue))]
    (is (= :ok (:status result)))
    (:state result)))

(defn- upper-run [counts]
  (let [initial (trial/begin (model/input :upper counts))
        first-turn (step initial 0)
        second-turn (step first-turn 1)
        priors [(link/first-prior counts)
                (link/next-prior first-turn)
                (link/next-prior second-turn)]
        {:keys [record verdict]} (trial/finish (step second-turn 3))]
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= {:status :ok} (link/check-handoffs priors record)))
    (is (= priors [(get-in record [:step 0 :handedFirst])
                   (get-in record [:step 0 :handedDown])
                   (get-in record [:step 1 :handedDown])]))
    (doseq [prior priors]
      (is (= 1 (reduce + prior)))
      (is (every? #(or (integer? %) (ratio? %)) prior)))
    {:turn first-turn :priors priors :record record}))

(deftest opening-prediction-from-the-counts
  (let [data (edn/read-string (slurp (io/resource "ants/a1/model.edn")))
        a (get-in data [:common :counts :a])
        d (get-in data [:upper :counts :d])
        expected (mapv (fn [column]
                         (reduce + (map (fn [weight row]
                                          (* (/ weight (reduce + d))
                                             (/ (row column) (reduce + row))))
                                        d a)))
                       (range 4))
        prior (link/first-prior upper)]
    (is (= [36/88 15/88 22/88 15/88] expected prior))
    (is (= 1 (reduce + prior)))
    (is (not= prior (link/first-prior (assoc upper :d [1 1 1 1]))))))

(deftest weighted-prediction-uses-both-supported-policies
  (let [{:keys [turn priors record]} (upper-run (assoc upper :e [3 0 1 0]))
        [p z1 q z2] (get-in record [:step 0 :posterior])
        ;; Cue 0 gives the filtered proportions [32 1 2 1]/36.
        ;; Under either action the empty share is (32/4 + 2 + 3/4)/36.
        empty (/ (+ 32/4 2 3/4) 36)
        loaded (- 1 empty)
        mixed [(* p empty) (* p loaded) (* q empty) (* q loaded)]
        ;; A has a matching weight of 8 and three other weights of 1.
        expected (mapv #(/ (+ 1 (* 7 %)) 11) mixed)
        assemble rollout/assemble-step]
    (is (and (pos? p) (pos? q) (zero? z1) (zero? z2)))
    (is (= mixed (get-in record [:step 0 :predictedNext])))
    (is (= expected (second priors)))
    (is (= 0 (get-in record [:step 0 :action])))
    (testing "changing only the selected label on the assembled step"
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (assoc (apply assemble args) :action 1))]
        (is (= expected (link/next-prior turn)))))
    (testing "altering the policy weights changes the actual posterior and forecast"
      (let [other (upper-run (assoc upper :e [1 0 3 0]))]
        (is (not= (get-in record [:step 0 :posterior])
                  (get-in other [:record :step 0 :posterior])))
        (is (not= expected (second (:priors other))))))))

(deftest checked-handoffs-start-lower-trials-and-reject-mismatches
  (let [{:keys [priors record turn]} (upper-run upper)
        counts (:lower model/initial-counts)]
    (doseq [prior (take 2 priors)]
      (let [result (lower/run (world/start 42) counts prior 0)]
        (is (= :ok (:status result)))
        (is (= :valid (get-in result [:verdict :run])
               (get-in result [:verdict :counts :QCountsValid])))
        (is (= prior (get-in result [:record :dHanded]) (get-in result [:record :step 0 :D])))
        (is (= (:d counts) (get-in result [:record :dBefore])))
        (is (= (mapv + (mapv #(* 255/256 %) (:d counts)) (:estimate result))
               (get-in result [:counts :d])))
        (is (not= (:d counts) (get-in result [:counts :d])))))
    (is (= {:status :refused :reason :inconsistent-handoff :index 1}
           (link/check-handoffs (assoc priors 1 (first priors)) record)))
    (is (= {:status :refused :reason :missing-handoff :index 2}
           (link/check-handoffs priors (update-in record [:step 1] dissoc :handedDown))))
    (is (= :missing-handoff (:reason (link/check-handoffs (pop priors) record))))
    (let [assemble rollout/assemble-step]
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (assoc (apply assemble args) :handedFirst [1 0 0 0]))]
        (is (= {:status :refused :reason :inconsistent-handoff :index 0}
               (link/next-prior turn))))
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (dissoc (apply assemble args) :handedDown))]
        (is (= {:status :refused :reason :missing-handoff :index 1}
               (link/next-prior turn)))))))
