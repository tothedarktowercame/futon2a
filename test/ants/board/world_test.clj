(ns ants.board.world-test
  (:require [ants.board.world :as world]
            [ants.worker.board-feed :as feed]
            [clojure.test :refer [deftest is testing]])
  (:import [java.util SplittableRandom]))

(defn- move [w ant action]
  (first (world/act w ant action)))

(defn- travel [w ant actions]
  (reduce #(move %1 ant %2) w actions))

(deftest seeded-board
  (let [w (world/board 4)]
    (is (= w (world/board 4)))
    (is (not= (:rich w) (:rich (world/board 1))))
    (is (= #{[6 3] [0 3] [6 0]} (:rich w)))
    (is (= {[6 3] 8 [0 3] 8 [6 0] 8 [3 4] 1} (:stocks w)))
    (is (= [0 -1] (get-in w [:workers :anna :dir])))
    (is (= [1 1] (get-in w [:workers :alice :dir])))
    (is (= 8 (get-in w [:config :mark-lifetime])))
    (is (= {:anna 0 :alice 0} (world/cues w))))
  (let [w (world/board 4 {:size [15 15] :ant-count 6 :rich-distance 7
                          :rich-count 5 :rich-stock 12 :near-stock 3})]
    (is (= [7 7] (:home w)))
    (is (= 3 (get-in w [:stocks [7 8]])))
    (is (= 5 (count (:rich w))))
    (is (every? #(= 12 (get-in w [:stocks %])) (:rich w)))
    (is (= #{:alice :anna :amelia :ava :aurora :abigail} (set (keys (:workers w)))))
    (is (= #{:only} (set (keys (:workers (world/board 4 {:names [:only]})))))))
  (is (thrown? clojure.lang.ExceptionInfo (world/board 4 {:names [:anna :anna]})))
  (is (thrown? clojure.lang.ExceptionInfo (world/board 4 {:rich-count 8})))
  (is (thrown? clojure.lang.ExceptionInfo (world/board 4 {:near [3 3]}))))

(defn- original-live-stocks [seed]
  ;; The original 15x15 sampling draws one long per ray, skipping the near patch.
  (let [rng (SplittableRandom. seed)
        sites [[7 4] [10 4] [10 7] [10 10] [4 10] [4 7] [4 4]]
        draws (mapv (fn [site] [(.nextLong rng) site]) sites)
        rich (map second (take 3 (sort-by first draws)))]
    (assoc (zipmap rich (repeat 8)) [7 8] 1)))

(deftest live-roster-uses-distinct-headings-with-the-original-food
  (let [options (select-keys feed/settings [:size :names])]
    (doseq [seed (range 200)]
      (testing (str "seed " seed)
        (let [w (world/board seed options)
              dirs (mapv :dir (vals (:workers w)))
              stocks (original-live-stocks seed)]
          (is (= 6 (count (distinct dirs))))
          (is (= stocks (:stocks w)))
          (is (= (disj (set (keys stocks)) [7 8]) (:rich w))))))))

(deftest a-long-roster-repeats-the-shuffled-order
  (let [names (mapv #(keyword (str "ant-" %)) (range 9))
        w (world/board 42 {:size [15 15] :names names})
        dirs (mapv #(get-in w [:workers % :dir]) names)]
    (is (= #{[0 -1] [1 -1] [1 0] [1 1] [-1 1] [-1 0] [-1 -1]}
           (set (take 7 dirs))))
    (is (= (take 2 dirs) (drop 7 dirs)))))

(deftest headings-and-edges
  (doseq [dir [[0 -1] [1 -1] [1 0] [1 1] [0 1] [-1 1] [-1 0] [-1 -1]]]
    (let [w (assoc-in (world/board 4) [:workers :alice :dir] dir)
          out (travel w :alice [:explore :explore :explore])
          back (move out :alice :explore)]
      (is (= (mapv #(+ 3 (* 3 %)) dir) (get-in out [:workers :alice :at])))
      (is (= (mapv #(+ 3 (* 2 %)) dir) (get-in back [:workers :alice :at])))
      (is (= (mapv - dir) (get-in back [:workers :alice :dir])))))
  (let [w (world/board 4 {:home [2 3] :near [1 3] :rich-count 0})]
    (is (= [1 3] (get-in (move w :anna :exploit) [:workers :anna :at])))
    (is (= [2 3] (get-in (move (move w :anna :exploit) :anna :exploit) [:workers :anna :at])))))

(deftest pickup-and-delivery
  (let [w (world/board 4)
        [out event] (world/act w :anna :exploit)
        [back home-event] (world/act out :anna :return)]
    (is (= {:from [3 3] :to [3 4] :pickup true :delivery false :mark false} event))
    (is (= 0 (get-in out [:stocks [3 4]])))
    (is (true? (get-in out [:workers :anna :cargo])))
    (is (= 5 (world/sense out :anna)))
    (is (true? (:delivery home-event)))
    (is (= {:anna 1} (:delivered back)))
    (is (false? (get-in back [:workers :anna :cargo])))
    (is (= 3 (world/sense back :anna)))
    (is (= (:delivered back) (:delivered (move back :anna :return)))))
  (let [{:keys [world cues]} (world/play 4 [[:alice :exploit] [:anna 0]])]
    (is (= [3 4] (get-in world [:workers :alice :at]) (get-in world [:workers :anna :at])))
    (is (= {:alice 5 :anna 1} cues))
    (is (= 1 (:round world)))
    (is (= 0 (get-in world [:stocks [3 4]])))))

(deftest scent-is-a-world-rule
  ;; Anna heads east to the rich patch at [6 3].
  (let [w (world/board 11 {:mark-lifetime 3})
        carrying (travel w :anna [1 1 1])
        [back event] (world/act carrying :anna 3)
        home (travel back :anna [:return :return])
        trail (move home :alice :follow)]
    (is (= 7 (get-in carrying [:stocks [6 3]])))
    (is (= 6 (world/sense carrying :anna)))
    (is (true? (:mark event)))
    (is (= {:toward [6 3] :life 3} (get-in back [:marks [5 3]])))
    (is (= 7 (world/sense back :anna)))
    (is (= 3 (world/sense home :alice)))
    (is (= [4 3] (get-in trail [:workers :alice :at])))
    (is (= [1 0] (get-in trail [:workers :alice :dir])))
    (is (= [5 3] (get-in (move trail :alice :explore) [:workers :alice :at])))
    (is (= [3 2 1 nil] (mapv #(get-in % [:marks [3 3] :life]) (take 4 (iterate world/tick home)))))
    (is (= 0 (world/sense (nth (iterate world/tick home) 3) :alice)))
    (is (= [5 3] (get-in (move carrying :anna :follow) [:workers :anna :at])))
    (is (= [-1 0] (get-in (move carrying :anna :follow) [:workers :anna :dir])))
    (is (empty? (:marks (first (world/act carrying :anna :return false)))))
    (doseq [action [:exploit :explore :follow]]
      (is (empty? (:marks (move carrying :anna action)))))
    (is (empty? (:marks (move w :anna :return))))
    (is (empty? (:marks (move (assoc-in w [:workers :anna :cargo] true) :anna :return))))
    (let [replaced (travel (world/tick home) :alice [:exploit :return])]
      (is (= {:toward [3 4] :life 3} (get-in replaced [:marks [3 3]]))))))

(deftest sensor-only-returns-a-cue-index
  (let [w (world/board 4)
        cells [[3 3] [4 3] [6 3] [6 3]]]
    (doseq [i (range 8)]
      (let [cell (cells (mod i 4))
            state (cond-> (-> w (assoc-in [:workers :anna :at] cell)
                              (assoc-in [:workers :anna :cargo] (>= i 4)))
                    (= 3 (mod i 4)) (assoc-in [:marks cell] {:toward [5 3] :life 2}))
            cue (world/sense state :anna)]
        (is (integer? cue))
        (is (= i cue))))
    (is (= 2 (world/sense (assoc-in w [:workers :anna :at] [6 3]) :anna)))
    (is (= 2 (world/sense (-> w (assoc-in [:workers :anna :at] [0 3])
                              (assoc-in [:stocks [0 3]] 99)) :anna)))))

(deftest viewer-rule-list
  (is (= '[exploit explore reverse-at-edge follow return-home update-heading
           pickup deposit mark-return tick cue-priority sense]
         (mapv :name world/rules)))
  (is (every? #(re-matches #"The world [^.]+\." (:doc %)) world/rules)))

(defn- total-food [w]
  (+ (reduce + (vals (:stocks w)))
     (count (filter :cargo (vals (:workers w))))
     (reduce + (vals (:delivered w)))))

(deftest generated-action-sequences-conserve-food
  (let [rng (SplittableRandom. 712)
        configs [{} {:size [9 11] :rich-distance 4 :ant-count 3}
                 {:size [15 15] :rich-distance 7 :ant-count 6 :rich-count 7 :near-stock 4}]]
    (doseq [config configs seed (range 80)]
      (let [w (world/board seed config)
            names (vec (keys (:workers w)))
            initial (total-food w)
            pairs (repeatedly (+ 30 (.nextInt rng 90))
                              #(vector (names (.nextInt rng (count names)))
                                       (world/action-order (.nextInt rng 4))))
            states (reductions (fn [state [i [ant action]]]
                                 (let [moved (move state ant action)]
                                   (if (zero? (mod (inc i) 5)) (world/tick moved) moved)))
                               w (map-indexed vector pairs))]
        (testing (str config " seed " seed)
          (is (every? #(and (= initial (total-food %))
                            (every? nat-int? (vals (:stocks %)))) states)))))))
