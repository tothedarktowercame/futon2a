(ns ants.a1.carry-test
  (:require [ants.a1.link :as link]
            [ants.a1.model :as model]
            [ants.a1.round :as round]
            [ants.board.model :as board]
            [clojure.test :refer [deftest is]]))

(def config (model/default-configuration))

(defn- counts [record side]
  (if (= side :before)
    {:a (get-in record [:wholeCounts :aBefore]) :c (get-in record [:wholeCounts :cBefore])
     :d (:dBefore record) :e (:eBefore record)}
    {:a (get-in record [:wholeCounts :aAfter]) :c (get-in record [:wholeCounts :cAfter])
     :d (:dAfter record) :e (:eAfter record)}))

(defn- check-grid [table]
  (let [values (flatten (vals table))]
    (is (every? #(integer? (* 256 %)) values))
    (is (every? #(<= (.bitLength (biginteger (if (ratio? %) (denominator %) 1))) 9) values))))

(defn- check-level [level records last-counts]
  (let [openings (mapv #(counts % :before) records)
        successors (conj (subvec openings 1) last-counts)]
    (is (= (level (model/initial-counts config)) (first openings)))
    (doseq [[record opening next] (map vector records openings successors)]
      (check-grid opening)
      (check-grid next)
      (is (= (board/novelty-weights (:a opening)) (get-in record [:step 0 :W])))
      (doseq [kind [:a :c :d :e]]
        (let [raw (flatten (get (counts record :after) kind))
              rounded (flatten (get next kind))]
          (is (= (count raw) (count rounded)))
          ;; The unique grid point in [q, q+1/256) is the upward rounding of q.
          (is (every? true? (map #(<= 0 (- %2 %1)) raw rounded)))
          (is (every? true? (map #(< (- %2 %1) 1/256) raw rounded))))))))

(deftest two-rounds-check-each-level-across-the-boundary
  (let [[first-round second-round :as rounds] (round/run-rounds config 24 2)
        lowers (vec (mapcat #(get-in % [:records :lower]) rounds))
        uppers (mapv #(get-in % [:records :upper]) rounds)
        valid {:status :ok :seams 1}]
    (is (= [:ok :ok] (mapv :status rounds)))
    (is (= {:lower [nil valid valid] :upper nil} (:chains first-round)))
    (is (= {:lower [valid valid valid] :upper valid} (:chains second-round)))
    (is (= (get-in first-round [:counts :lower]) (counts (lowers 3) :before)))
    (is (= (get-in first-round [:counts :upper]) (counts (uppers 1) :before)))
    (check-level :lower lowers (get-in second-round [:counts :lower]))
    (check-level :upper uppers (get-in second-round [:counts :upper]))
    (doseq [result rounds]
      (is (= :ok (:status (link/check-handoffs (:priors result) (get-in result [:records :upper])))))
      (doseq [[prior local] (map vector (:priors result) (get-in result [:records :lower]))]
        (is (= prior (:dHanded local) (get-in local [:step 0 :D])))
        (is (= (:dAfter local)
               (mapv #(+ (* (:omegaD local) %1) %2) (:dBefore local) (first (:smoothed local)))))))
    (is (= (mapv #(dissoc % :timings) rounds)
           (mapv #(dissoc % :timings) (round/run-rounds config 24 2))))))

(deftest changed-count-refuses-the-whole-next-round
  (let [previous (first (round/run-rounds config 24 1))]
    (doseq [level [:lower :upper]]
      (let [altered (update-in previous [:counts level :d 0] + 1/256)
            result (round/run-round config altered)]
        (is (= :refused (:status result)))
        (is (= level (:level result)))
        (is (= :qcarries (:reason result) (:kind result)))
        (is (= :d (:part result)))
        (is (= (:world previous) (:world result)))
        (is (= [] (:events result)))
        (is (nil? (:counts result)))))))
