(ns ants.board.turn-test
  (:require [ants.board.model :as model]
            [ants.board.turn :as turn]
            [ants.board.world :as world]
            [ants.v2.demo :as demo]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.run-record :as run-record]
            [futon2.aif.generic.transcendental :as real]
            [futon2.aif.generic.trial :as trial]))

(deftest local-model-is-normalized
  (let [{:keys [status A B C D E policy-order novelty]} (generic/model-from-counts
                                                        (model/input model/initial-counts))]
    (is (= :ok status))
    (is (= [[0] [1] [2] [3]] policy-order (:policies E)))
    (is (= [1 1 1 1] (:weights E)))
    (is (= 8 (count A) (count D) (count novelty)))
    (is (= 4 (count B)))
    (is (every? #(= 8 (count %)) B))
    (doseq [row (concat A (mapcat identity B) C [D])]
      (is (= 8 (count row)))
      (is (= 1 (reduce + row))))
    ;; W[o,s] = (1/a[s,o] - 1/sum(a[s]))/2. Rows 1 and 6 total 15 and 60.
    (is (= 7/240 (get-in novelty [1 1])))
    (is (= 7/960 (get-in novelty [6 6])))
    (is (= 7/60 (get-in novelty [0 6])))))

(deftest fresh-home-decision
  (let [board (world/board 1)
        result (turn/move board :alice model/initial-counts)
        step (get-in result [:record :step 0])]
    (is (= :ok (:status result)))
    (is (= :explore (:action result)))
    (is (= 1 (:action step) (:action-index result)))
    (is (= [1.957931 1.953709 2.496383 2.319571]
           (mapv #(/ (Math/round (* 1e6 (double %))) 1e6) (:G step))))
    (is (= :valid (:run (:verdict result))))
    (is (= :valid (get-in result [:verdict :counts :QCountsValid])))
    (is (= (:verdict result) (trial/check-record (:record result))))
    (is (= {:status :ok} (:completion result)
           (demo/check-completion 1 result (:trace result))))
    (is (= [2 3] (get-in result [:world :workers :alice :at])))
    (is (= (get-in board [:workers :anna]) (get-in result [:world :workers :anna])))
    (is (= 0 (get-in result [:world :round])))
    (is (= 1 (:next-cue result) (world/sense (:world result) :alice)
           (get-in result [:record :step 1 :obs])))
    (let [next (turn/move (:world result) :alice model/initial-counts)]
      (is (= :ok (:status next)))
      (is (= (:next-cue result) (get-in next [:record :step 0 :obs]))))))

(deftest no-action-with-uniform-counts
  (let [board (world/board 1)
        counts (assoc model/initial-counts :a (vec (repeat 8 (vec (repeat 8 1)))))
        result (turn/move board :alice counts)]
    (is (= :indeterminate (:status result)))
    (is (= :action-masses-overlap (:reason result)))
    (is (identical? board (:world result)))
    (is (nil? (:event result)))
    (is (nil? (:record result)))))

(deftest no-tie-breaking-or-uncertified-action
  (let [board (world/board 1)
        step trial/step]
    (with-redefs [trial/step (fn [& args]
                               (assoc-in (apply step args) [:state :action]
                                         {:status :selected-tied :actions [0 1]}))]
      (let [result (turn/move board :alice model/initial-counts)]
        (is (= :indeterminate (:status result)))
        (is (= :tied-actions (:reason result)))
        (is (identical? board (:world result)))))))

(deftest altered-record-cannot-spend-food
  ;; Anna is one step short of the rich patch, so this move would spend a crumb.
  (let [board (reduce (fn [w _] (first (world/act w :anna :explore))) (world/board 11) (range 2))
        result (turn/move board :anna model/initial-counts)
        changed-count (update-in result [:record :wholeCounts :aAfter 0 0] inc)
        changed-action (assoc-in result [:record :step 0 :action] 0)]
    (is (= :ok (:status result)))
    (is (= :explore (:action result)))
    (is (= 7 (get-in result [:world :stocks [6 3]])))
    (is (= 6 (:next-cue result)))
    (is (= :invalid-counts-verdict (:reason (turn/apply-move board :anna changed-count))))
    (is (= :invalid-run-verdict (:reason (turn/apply-move board :anna changed-action))))
    (doseq [[name bad] [[:count changed-count] [:action changed-action]
                        [:completion (assoc-in result [:completion :status] :refused)]
                        [:run (assoc-in result [:verdict :run] :invalid)]
                        [:counts (assoc-in result [:verdict :counts :QCountsValid] :invalid)]]]
      (testing (str name)
        (let [refusal (turn/apply-move board :anna bad)]
          (is (= :refused (:status refusal)))
          (is (identical? board (:world refusal)))
          (is (= 8 (get-in refusal [:world :stocks [6 3]])))
          (is (= [5 3] (get-in refusal [:world :workers :anna :at])))
          (is (nil? (:event refusal))))))))

(deftest cached-production-keeps-record-checks-independent
  (let [board (world/board 1)
        cache #'real/*ln-interval-cache*
        producer (atom nil)
        checks (atom [])
        finish trial/finish
        check run-record/check-run-valid]
    (with-redefs [trial/finish (fn [state]
                                 (reset! producer @cache)
                                 (finish state))
                  run-record/check-run-valid (fn [record]
                                               (swap! checks conj @cache)
                                               (check record))]
      (let [move (turn/move board :alice model/initial-counts)
            changed (assoc-in move [:record :step 0 :action] 0)]
        (is (= :ok (:status move)))
        (is (some? @producer))
        (is (nil? @cache))
        (reset! checks [])
        (let [refusal (turn/apply-move board :alice changed)]
          (is (= :refused (:status refusal)))
          (is (identical? board (:world refusal)))
          (is (seq @checks))
          (is (every? #(and (some? %) (not (identical? @producer %))) @checks)))))))

(deftest stale-cue-refuses-publication
  (let [board (world/board 1)
        result (turn/move board :alice model/initial-counts)
        changed (assoc-in board [:marks [3 3]] {:life 3 :toward [4 3]})
        reply (turn/apply-move changed :alice result)]
    (is (= :refused (:status reply)))
    (is (= :trace-observation-mismatch (:reason reply)))
    (is (identical? changed (:world reply)))))
