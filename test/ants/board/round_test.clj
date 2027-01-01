(ns ants.board.round-test
  (:require [ants.board.model :as model]
            [ants.board.round :as round]
            [ants.board.turn :as turn]
            [ants.board.world :as world]
            [ants.worker.board-view :as view]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.carry :as carry]))

(def roster [:alice :anna :amelia :ava :aurora :abigail])

(defn- total-food [world]
  (+ (reduce + (vals (:stocks world)))
     (count (filter :cargo (vals (:workers world))))
     (reduce + (vals (:delivered world)))))

(deftest six-workers-on-the-large-board
  (let [board (world/board 42 {:size [15 15] :names roster})
        rounds (take 12 (rest (iterate #(round/run-round (:world %) (:workers %))
                                     {:world board :workers {}})))]
    (doseq [[i result] (map-indexed vector rounds)]
      (testing (str "round " (inc i))
        (let [frame (round/frame result)]
          (is (= roster (:order result)))
          (is (= 'release-order (get-in result [:rule :name])))
          (is (= (inc i) (:round (:world result)) (:round frame)))
          (is (= (total-food board) (total-food (:world result))))
          (is (= 6 (count (:moves result)) (count (:ants frame))))
          (is (view/valid? frame))
          (is (= ["Alice" "Anna" "Amelia" "Ava" "Aurora" "Abigail"] (mapv :name (:ants frame))))
          (doseq [[ant display] (map vector roster (:ants frame))]
            (let [move (get-in result [:moves ant])]
              (if (= :ok (:status move))
                (do
                  (is (= (name (:action move)) (:action display)))
                  (is (= :valid (get-in move [:verdict :run])))
                  (is (= :valid (get-in move [:verdict :counts :QCountsValid])))
                  (is (= :ok (get-in move [:completion :status])))
                  (when (pos? i)
                    (is (= {:status :ok :seams 1} (:chain move)))))
                (do
                  (is (nil? (:action display)))
                  (is (= (:reason move) (get-in result [:failures ant :reason]))))))))))
    (doseq [ant roster]
      (let [moves (filter #(= :ok (:status %)) (map #(get-in % [:moves ant]) rounds))]
        (is (= {:status :ok :seams (dec (count moves))}
               (carry/check-chain-rounded 8 (mapv carry/chain-entry moves))))))))

(deftest each-worker-uses-only-its-own-state
  (let [board (world/board 42 {:names [:alice :anna]})
        first-round (round/run-round board)
        workers (:workers first-round)
        baseline (round/run-round (:world first-round) workers)
        changed (update-in workers [:anna :record :dAfter 0] inc)
        result (round/run-round (:world first-round) changed)
        alice-only (round/run-round (:world first-round) (select-keys workers [:alice]))]
    (is (= (get-in baseline [:moves :alice :record])
           (get-in result [:moves :alice :record])
           (get-in alice-only [:moves :alice :record])))
    (is (= {:status :refused :reason :not-finish-result} (get-in result [:failures :anna])))
    (is (= (get-in first-round [:world :workers :anna]) (get-in result [:world :workers :anna])))
    (is (= (get-in baseline [:world :workers :alice]) (get-in result [:world :workers :alice])))
    (is (nil? (get-in (round/frame result) [:ants 1 :action])))))

(deftest one-bad-input-does-not-stop-the-round
  (let [board (world/board 4)
        first-round (round/run-round board)
        previous (get-in first-round [:workers :anna])
        prepared (:input (model/successor previous))
        bad (update-in prepared [:counts :a 0 0] inc)
        workers (assoc-in (:workers first-round) [:anna :prepared] bad)
        result (round/run-round (:world first-round) workers)
        only-alice (turn/advance (:world first-round) :alice (get-in workers [:alice]))]
    (is (= :carry-count-mismatch (get-in result [:failures :anna :reason])))
    (is (= (world/tick (:world only-alice)) (:world result)))
    (is (= (get-in workers [:anna]) (get-in result [:workers :anna])))
    (is (= :ok (get-in result [:moves :alice :status])))
    (is (view/valid? (round/frame result))))
  (let [board (world/board 4)
        uniform (assoc model/initial-counts :a (vec (repeat 8 (vec (repeat 8 1)))))
        result (round/run-round board {:anna {:counts uniform}})]
    (is (= {:status :indeterminate :reason :action-masses-overlap}
           (get-in result [:failures :anna])))
    (is (= (get-in board [:workers :anna]) (get-in result [:world :workers :anna])))
    (is (= :ok (get-in result [:moves :alice :status])))
    (is (= 1 (get-in result [:world :round])))))

(deftest thread-count-preserves-the-whole-trial
  (let [board (world/board 42 {:size [15 15] :names roster})
        run (fn [threads]
              (binding [round/*decision-threads* threads]
                (loop [world board workers {} results []]
                  (if (= 12 (:round world))
                    results
                    (let [result (round/run-round world workers)
                          moves (mapv (:moves result) roster)]
                      (is (every? #(= :ok (:status %)) moves))
                      (is (every? #(nat-int? (:ms %)) moves))
                      (recur (:world result) (:workers result)
                             (conj results [(round/frame result) (mapv #(dissoc % :ms) moves)])))))))]
    (is (= (run 1) (run 6)))))

(deftest a-mark-arriving-after-sensing-is-recorded-at-publication
  ;; Alice's southeast ray has no food, so her return leaves home unmarked.
  (let [board (world/board 4)
        first-move (turn/move board :alice model/initial-counts)
        alice (nth (iterate #(turn/advance (:world %) :alice %) first-move) 5)
        loaded (first (world/act (:world alice) :anna :exploit))
        result (round/run-round loaded {:alice alice})
        move (get-in result [:moves :alice])
        display (get-in (round/frame result) [:ants 1])]
    (is (true? (get-in result [:moves :anna :event :mark])))
    (is (= :ok (:status move)))
    (is (= 0 (:cue move) (get-in move [:record :step 0 :obs])))
    (is (= :exploit (:action move)))
    (is (= {:old 0 :new 3} (:cue-change move) (:cue-change display)))
    (is (= [3 4] (:cell display)))
    (is (view/valid? (round/frame result)))))

(deftest altered-thread-result-cannot-spend-food
  (let [board (reduce (fn [w _] (first (world/act w :anna :explore))) (world/board 4) (range 2))
        original turn/prepare-move]
    (with-redefs [turn/prepare-move (fn [world ant counts]
                                     (let [proposal (original world ant counts)]
                                       (if (= :anna ant)
                                         (assoc-in proposal [:record :step 0 :action] 0)
                                         proposal)))]
      (let [result (round/run-round board)
            only-alice (turn/move board :alice model/initial-counts)]
        (is (= :refused (get-in result [:failures :anna :status])))
        (is (= :ok (get-in result [:moves :alice :status])))
        (is (= (world/tick (:world only-alice)) (:world result)))))))
