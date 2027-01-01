(ns ants.board.carry-test
  (:require [ants.board.model :as model]
            [ants.board.turn :as turn]
            [ants.board.world :as world]
            [ants.v2.demo :as demo]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.carry :as carry]
            [futon2.aif.generic.trial :as trial]))

(defn- lean-w [a]
  ;; Compute directly in cue order, independently of the model adapter.
  (vec (for [o (range 8)]
         (vec (for [row a
                    :let [total (reduce + row) cell (nth row o)]]
                (/ (- total cell) (* 2 total cell)))))))

(defn- home-scores [move]
  (mapv #(/ (Math/round (* 1e6 (double %))) 1e6)
        (take 2 (get-in move [:record :step 0 :G]))))

(deftest alice-learns-on-the-return-to-home
  (let [board (world/board 1)
        first-move (turn/move board :alice model/initial-counts)
        moves (vec (take 7 (iterate #(turn/advance (:world %) :alice %) first-move)))
        last-move (peek moves)]
    (is (= [:explore :explore :explore :explore :explore :explore :exploit]
           (mapv :action moves)))
    (is (= [[4 4] [5 5] [6 6] [5 5] [4 4] [3 3] [3 4]]
           (mapv #(get-in % [:world :workers :alice :at]) moves)))
    (is (= [1.957931 1.953709] (home-scores first-move)))
    (is (= [1.929025 1.937948] (home-scores last-move)))
    (is (= [139/128 4281/256 1 1 1 1 1 1]
           (get-in last-move [:record :wholeCounts :aBefore 1])))
    (is (= [539/256 721/128 147/128 271/256 33/32 33/32 271/256 33/32]
           (get-in last-move [:record :dBefore])))
    (is (= {:status :ok :seams 6}
           (carry/check-chain-rounded 8 (mapv carry/chain-entry moves))))
    (doseq [[i move] (map-indexed vector moves)]
      (testing (str "move " (inc i))
        (let [before (if (zero? i) board (:world (moves (dec i))))
              record (:record move)
              verdict (trial/check-record record)
              cue (world/sense before :alice)]
          (is (= :ok (:status move)))
          (is (= :valid (:run verdict)))
          (is (= :valid (get-in verdict [:counts :QCountsValid])))
          (is (= verdict (:verdict move)))
          (is (= {:status :ok} (:completion move) (demo/check-completion 1 move (:trace move))))
          (is (= cue (get-in record [:step 0 :obs])))
          (is (= (:next-cue move) (get-in record [:step 1 :obs]) (world/sense (:world move) :alice)))
          (is (= 0 (get-in move [:world :round])))
          (is (= (get-in board [:workers :anna]) (get-in move [:world :workers :anna])))
          (when (pos? i)
            (let [previous (moves (dec i))
                  carried (get-in (model/successor previous) [:input :counts :a])]
              (is (= {:status :ok :seams 1} (:chain move)))
              (is (= (:next-cue previous) cue))
              (is (= carried (get-in record [:wholeCounts :aBefore])))
              (is (= (lean-w carried) (get-in record [:step 0 :W]) (get-in record [:step 1 :W]))))))))
    (is (true? (get-in last-move [:world :workers :alice :cargo])))
    (is (= 0 (get-in last-move [:world :stocks [3 4]])))))

(deftest changed-carry-is-rejected-before-enactment
  (let [previous (turn/move (world/board 4) :anna model/initial-counts)
        board (:world previous)
        prepared (:input (model/successor previous))]
    (is (= :ok (:status previous)))
    (is (= :ok (:status (turn/advance board :anna previous prepared))))
    (with-redefs [world/act (fn [& _] (throw (ex-info "Unexpected enactment" {})))]
      (doseq [[reason changed] [[:carry-count-mismatch (update-in prepared [:counts :a 1 1] inc)]
                                [:carry-novelty-mismatch (update-in prepared [:novelty 1 1] inc)]
                                [:carry-input-mismatch (assoc prepared :beta-prior 2)]]]
        (let [result (turn/advance board :anna previous changed)]
          (is (= :refused (:status result)))
          (is (= reason (:reason result)))
          (is (identical? board (:world result)))
          (is (nil? (:event result)))))
      (is (= :worker-mismatch (:reason (turn/advance board :alice previous))))
      (is (= :cue-mismatch (:reason (turn/advance (world/board 4) :anna previous))))
      (is (= :not-finish-result
             (:reason (turn/advance board :anna (update-in previous [:record :dAfter 0] inc))))))))
