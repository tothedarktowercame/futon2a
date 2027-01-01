(ns ants.a1.check-test
  (:require [ants.a1.check :as check]
            [ants.a1.feed :as feed]
            [ants.a1.link :as link]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.round :as round]
            [ants.a1.world :as world]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.trial :as trial]))

(def config (model/default-configuration))

(def opening {:world (world/start 24) :counts (model/initial-counts config) :next-reading 0})
(def rounds (delay (round/run-rounds config 24 2)))

(defn- valid-records? [{:keys [lower upper]}]
  (every? (fn [record]
            (let [verdict (trial/check-record record)]
              (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid]))))
          (conj lower upper)))

(defn- rejects [start result part reason]
  (is (valid-records? (:records result)))
  (let [audit (check/check-round config start result)]
    (is (= :invalid (:status audit)))
    (is (= :passed (get-in audit [:parts :records :status])))
    (is (= :failed (get-in audit [:parts part :status])))
    (is (= reason (get-in audit [:parts part :reason])))
    (get-in audit [:parts part])))

(deftest both-rounds-pass-without-the-producers
  (let [[first-round second-round] @rounds
        unavailable (fn [& _] (throw (ex-info "Called a producer" {})))]
    (with-redefs [round/run-round unavailable lower/run unavailable
                  link/first-prior unavailable link/next-prior unavailable
                  link/check-handoffs unavailable link/check-upward unavailable
                  link/step-up unavailable link/finish-upper unavailable]
      (doseq [[start result] [[opening first-round] [first-round second-round]]]
        (let [audit (check/check-round config start (dissoc result :verdicts :stopped :chains :timings))]
          (is (= :valid (:status audit)))
          (is (= #{:records :down :up :prefixes :world :chains} (set (keys (:parts audit)))))
          (is (every? #(= :passed (:status %)) (vals (:parts audit)))))))))

(deftest messages-and-order
  (let [result (first @rounds)
        wrong-prior [1/4 1/4 1/4 1/4]
        different (lower/run config (:world opening) (:lower (model/initial-counts config)) wrong-prior 0)]
    (testing "A valid local trial with a different opening prior"
      (is (= :ok (:status different)))
      (is (= wrong-prior (get-in different [:record :dHanded])))
      (rejects opening (assoc-in result [:records :lower 0] (:record different))
               :down :handed-prior))
    (testing "The published downward message itself"
      (rejects opening (assoc-in result [:priors 0] wrong-prior) :down :handed-prior))
    (testing "The upward message is a distribution but differs from the estimate"
      (rejects opening (assoc-in result [:receipts 0 :xi] wrong-prior) :up :xi-mismatch))
    (testing "A swap of valid local records"
      (let [[a b c] (get-in result [:records :lower])]
        (rejects opening (assoc-in result [:records :lower] [b a c]) :down :handed-prior)))))

(deftest the-world-and-the-terminal-reading
  (let [result (first @rounds)
        terminal (get-in result [:records :lower 2])
        reading (dec (:next-reading result))
        cue (get-in terminal [:rcv 0 :value])
        ;; A different sensor draw at the same opening, with the same prior
        ;; and counts, keeps the replacement record independently valid.
        other-world (first (for [seed (range 100)
                                 :let [w (assoc (:world result) :seed seed)]
                                 :when (not= cue (world/sense w reading))]
                             w))
        counts {:a (get-in terminal [:wholeCounts :aBefore])
                :c (get-in terminal [:wholeCounts :cBefore])
                :d (:dBefore terminal) :e (:eBefore terminal)}
        replacement (lower/run config other-world counts (:dHanded terminal) reading)]
    (is (= 0 (:stop terminal)))
    (is (= :ok (:status replacement)))
    (is (not= cue (get-in replacement [:record :rcv 0 :value])))
    (let [fault (rejects opening (assoc-in result [:records :lower 2] (:record replacement))
                         :world :cue-mismatch)]
      (is (= [2 0 reading] ((juxt :turn :step :reading) fault))))
    (rejects opening (assoc-in result [:events 1 :pickup] true) :world :event-mismatch)
    (rejects opening (update-in result [:world :store] inc) :world :final-world)
    (rejects opening (update result :events conj (first (:events result))) :prefixes :action-prefix)
    (rejects opening (update-in result [:records :lower] conj terminal) :prefixes :lower-run-count)))

(deftest count-tampering-at-either-level
  (let [[first-round second-round] @rounds]
    (doseq [level [:upper :lower]]
      (let [altered (update-in first-round [:counts level :d 0] + 1/256)]
        (is (= level (:level (rejects opening altered :chains :outgoing-counts))))
        (is (= level (:level (rejects altered second-round :chains :opening-counts))))))))

(deftest the-audit-binds-the-requested-model
  (let [diagonal (mapv (fn [i row] (assoc row i 4)) (range) (get-in config [:common :counts :a]))]
    (doseq [[path value part reason field echoed]
            [[[:lower :stop-test :bound] 0 :records :testBound :testBound ["lower" "stop-bound"]]
             [[:lower :stop-test :bound] 1/4 :records :testBound :testBound ["lower" "stop-bound"]]
             [[:common :beta-prior] 1/2 :records :beta0 :beta0 ["upper" "beta-prior"]]
             [[:common :rates :eta-a] 0 :records :etaA :etaA ["lower" "rates" "eta-a"]]
             [[:common :rates :omega-e] 1 :records :omegaE :omegaE ["upper" "rates" "omega-e"]]
             [[:common :counts :a] diagonal :chains :opening-a :a ["lower" "a" "diagonal" 0]]
             [[:upper :counts :d 0] 8 :chains :opening-d :d ["upper" "d" 0]]]]
      (testing (str path " = " value)
        (let [changed (assoc-in config path value)
              start (feed/start changed 24)
              run (feed/advance start)
              result (:previous run)
              wrong (check/check-round config start result)
              failure (get-in wrong [:parts part])]
          (is (= :ok (:status result)))
          (is (= :valid (:status (check/check-round changed start result))))
          (is (= :invalid (:status wrong)))
          (is (= [:failed reason field] ((juxt :status :reason :field) failure)))
          (is (= (if (vector? value) 4 value)
                 (edn/read-string (get-in run (into [:row "settings"] echoed)))))
          (when (= field :etaA)
            (is (= (:events (first @rounds)) (:events result)))))))))

(deftest each-step-and-trial-must-match
  (let [result (first @rounds)]
    (doseq [[path value field]
            [[[:records :upper :step 2 :beta0] 2 :beta0]
             [[:records :lower 1 :step 1 :beta0] 2 :beta0]
             [[:records :lower 2 :testStatistic] :estimate-uncertainty :testStatistic]
             [[:records :lower 2 :etaC] 0 :etaC]
             [[:records :upper :etaE] 0 :etaE]
             [[:records :lower 1 :omegaA] 1 :omegaA]
             [[:records :upper :omegaC] 1 :omegaC]
             [[:records :lower 2 :omegaD] 1 :omegaD]]]
      (let [audit (check/check-round config opening (assoc-in result path value))]
        (is (= :invalid (:status audit)))
        (is (= field (get-in audit [:parts :records :reason])))))
    (let [audit (check/check-round (assoc-in config [:common :horizon] 3) opening result)]
      (is (= :horizon (get-in audit [:parts :records :reason]))))
    (let [audit (check/check-round (assoc-in config [:common :carry :grid-exponent] 7) opening result)]
      (is (= :carry-grid (get-in audit [:parts :chains :reason]))))))
