(ns ants.v2.variables-test
  (:require [ants.v2.demo :as demo]
            [ants.v2.main :as main]
            [ants.v2.variables :as variables]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon2.aif.generic.trial :as trial]))

(defn- first-step [input]
  (let [result (demo/run-trial 42 input)]
    (is (= :ok (:status result)))
    (first (get-in result [:record :step]))))

(deftest habit-bias-raises-the-delivery-policy-mass
  (let [input (variables/episode-model)
        biased (first-step input)
        flat (first-step (assoc-in input [:counts :e] [1 1 1 1]))]
    (is (= (:F flat) (:F biased)))
    (is (= (:G flat) (:G biased)))
    (is (= (:beta flat) (:beta biased)))
    (is (< (get-in flat [:posterior 1]) (get-in biased [:posterior 1])))))

(deftest unequal-sensor-reliability-distinguishes-policy-ambiguity
  (let [input (variables/episode-model)
        symmetric (assoc-in input [:counts :a] (get-in (demo/bundled-model 2) [:counts :a]))
        ambiguity #(mapv :value (:ambiguity (first-step %)))
        varied (ambiguity input)
        flat (ambiguity symmetric)]
    (is (< (varied 1) (varied 0)))
    (is (apply = flat))))

(deftest rare-cues-lower-expected-free-energy
  (let [input (variables/episode-model)
        novel (first-step input)
        zero (first-step (dissoc input :novelty))
        credit (mapv :value (:novelty novel))]
    (is (> (get-in input [:novelty 0 1]) (get-in input [:novelty 1 1])))
    (is (every? pos? credit))
    (is (not (apply = credit)))
    (is (every? zero? (map :value (:novelty zero))))
    (is (= (:risk novel) (:risk zero)))
    (is (= (:ambiguity novel) (:ambiguity zero)))
    (is (= (:G novel) (mapv - (:G zero) credit)))
    (is (not= (:posterior novel) (:posterior zero)))))

(deftest command-prints-the-checked-episode-and-the-page-data
  (let [check trial/check-record
        checked (atom [])
        output (with-redefs [trial/check-record
                             (fn [record]
                               (swap! checked conj record)
                               (check record))]
                 (with-out-str (main/-main "--variables")))
        forms (edn/read-string (str "[" output "]"))
        rows (pop forms)
        record (last @checked)]
    (is (= #{:o :s :belief :A :B :C :D :E :F :G :risk :ambiguity :novelty
             :policy-posterior :action :precision :learning-counts}
           (set (map :id rows))))
    (is (every? true? (map :exercised? rows)))
    (is (= (edn/read-string (slurp (io/resource "ants-a0-variables.edn"))) rows))
    (is (= [0 2 3] (mapv :obs (:step record))))
    (is (= [0 1 nil] (mapv :action (:step record))))
    (is (= {:run :valid :QCountsValid :valid} (peek forms)))
    (is (= :valid (:run (check record))))
    (is (= :invalid (:run (check (assoc-in record [:step 1 :action] 0)))))))
