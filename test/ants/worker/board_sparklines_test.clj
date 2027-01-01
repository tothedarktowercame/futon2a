(ns ants.worker.board-sparklines-test
  (:require [ants.board.model :as model]
            [ants.board.round :as round]
            [ants.worker.board-feed :as feed]
            [ants.worker.board-sparklines :as spark]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]))

(defn- read-feed [board query]
  (let [[status body] (feed/response board query)]
    (is (= 200 status))
    (json/read-str body :key-fn keyword)))

(defn- run-feed
  "Two real consecutive rounds of seed 42, computed like the feed tests."
  [board]
  (read-feed board "from=1")
  (.join ^Thread (:producer @(:current board)) 30000)
  (:rounds (read-feed board "from=1")))

(defn- policy [worker action]
  (first (filter #(= action (:action %)) (:policies (:variables worker)))))

(deftest series-match-the-feed-rows
  (let [rounds (run-feed (feed/create 2))
        [first-round second-round] rounds
        alice1 (first (:workers first-round))
        alice2 (first (:workers second-round))]
    (is (= [1 2] (mapv :revision rounds)))
    (is (= "Alice" (:name alice1) (:name alice2)))
    ;; Per-policy G and Q(π): every series value is the feed row's value.
    (doseq [action ["exploit" "explore" "follow" "return"]]
      (doseq [id ["G" "Q(π)"]]
        (is (= [(get (policy alice1 action) (keyword id))
                (get (policy alice2 action) (keyword id))]
               (mapv :value (spark/series [id action] rounds "Alice"))))))
    ;; The feed contract's round-1 numbers, independently of the extractor.
    (is (= 1.957931 (:value (first (spark/series ["G" "exploit"] rounds "Alice")))))
    (is (= 0.304468 (:value (first (spark/series ["Q(π)" "exploit"] rounds "Alice")))))
    ;; Scalars.
    (is (= [(:β (:variables alice1)) (:β (:variables alice2))]
           (mapv :value (spark/series "β" rounds "Alice"))))
    (is (= (mapv (fn [w] (reduce max (map :value (get (:variables w) (keyword "Q(s)")))))
                 [alice1 alice2])
           (mapv :value (spark/series "Q(s)" rounds "Alice"))))
    (doseq [id ["c" "d" "e"]]
      (is (= (mapv (fn [w] (reduce + (map :value (:after (get (:variables w) (keyword id))))))
                   [alice1 alice2])
             (mapv :value (spark/series id rounds "Alice")))))
    (is (= (mapv (fn [w] (reduce + (map (fn [{:keys [before after]}] (- after before))
                                        (get-in (:variables w) [:a :changed]))))
                 [alice1 alice2])
           (mapv :value (spark/series "a" rounds "Alice"))))
    ;; Stepping back truncates: only what was known at round 1.
    (is (= [{:round 1 :value (:β (:variables alice1))}]
           (spark/truncate "β" rounds "Alice" 0)))
    ;; A copy that drops the first round must not pass as the same history.
    (is (not= (mapv :value (spark/series "β" rounds "Alice"))
              (mapv :value (spark/series "β" (subvec rounds 1) "Alice"))))
    (is (not= (spark/truncate "β" rounds "Alice" 0)
              (spark/truncate "β" (subvec rounds 1) "Alice" 0)))
    (is (= [(:β (:variables alice1)) (:β (:variables alice2))]
           (spark/extent [(spark/series "β" rounds "Alice")])))))

(deftest refused-and-indeterminate-rounds-leave-gaps
  (let [board (feed/create 2)
        run round/run-round
        uniform (assoc model/initial-counts :a (vec (repeat 8 (vec (repeat 8 1)))))]
    (with-redefs [round/run-round
                  (fn [world workers]
                    (run world (if (zero? (:round world))
                                 {:amelia {:counts uniform}}
                                 (update-in workers [:anna :record :dAfter 0] inc))))]
      (let [rounds (run-feed board)
            [first-round second-round] rounds
            anna1 (nth (:workers first-round) 1)
            amelia2 (nth (:workers second-round) 2)]
        (is (= "refused" (:status (nth (:workers second-round) 1))))
        (is (= "indeterminate" (:status (nth (:workers first-round) 2))))
        ;; Amelia's first round is indeterminate: a gap, not a zero.
        (is (= [nil (:β (:variables amelia2))]
               (mapv :value (spark/series "β" rounds "Amelia"))))
        ;; Anna is refused in round 2: a gap at round 2.
        (is (= [(:β (:variables anna1)) nil]
               (mapv :value (spark/series "β" rounds "Anna"))))
        (is (= [(:β (:variables anna1)) nil]
               (mapv :value (spark/truncate "β" rounds "Anna" 1))))
        (is (nil? (spark/extent [(spark/series "β" [(first rounds)] "Amelia")])))))))
