(ns ants.a1.world-test
  (:require [ants.a1.world :as world]
            [clojure.test :refer [deftest is testing]])
  (:import [java.util SplittableRandom]))

(deftest a-trip-through-the-shaft
  (let [start (world/start 42 {:stock 2 :store 3})
        [loaded pickup] (world/act start :work)
        [below crossing] (world/act loaded :tend)
        [fed deposit] (world/act below :work)
        [surface ascent] (world/act fed :forage)]
    (is (= :alice (:ant start)))
    (is (= [0 1 3 2 0] (mapv world/condition [start loaded below fed surface])))
    (is (= [2 1 1 1 1] (mapv :stock [start loaded below fed surface])))
    (is (= [3 3 3 4 4] (mapv :store [start loaded below fed surface])))
    (is (= [false true true false false] (mapv :cargo [start loaded below fed surface])))
    (is (= [:picked-up :tend :deposited :forage] (mapv :effect [pickup crossing deposit ascent])))
    (is (= [true false false false] (mapv :pickup [pickup crossing deposit ascent])))
    (is (= [false false true false] (mapv :deposit [pickup crossing deposit ascent])))
    (is (= [false true false true] (mapv :crossed-shaft [pickup crossing deposit ascent])))
    (is (= [:above :below] ((juxt :from :to) crossing)))
    (is (= [:below :above] ((juxt :from :to) ascent)))
    (is (= [42 42 42 42 42] (mapv :seed [start loaded below fed surface])))))

(deftest no-transfer-is-an-ordinary-event
  (let [empty (world/start 4 {:stock 0})
        below (first (world/act empty :tend))
        carrying (first (world/act (world/start 4) :work))]
    (doseq [[before action effect] [[empty :work :empty-patch]
                                    [below :work :empty-jaws]
                                    [carrying :work :already-carrying]
                                    [carrying :inspect :inspected]
                                    [below :inspect :inspected]]]
      (testing (name effect)
        (let [[after event] (world/act before action)]
          (is (identical? before after))
          (is (= effect (:effect event)))
          (is (= [false false false false]
                 ((juxt :changed? :pickup :deposit :crossed-shaft) event))))))))

(defn- total [{:keys [stock cargo store]}]
  (+ stock store (if cargo 1 0)))

(deftest food-is-conserved-after-each-action
  (let [actions (into world/upper-actions world/lower-actions)]
    (doseq [seed (range 300)]
      (let [rng (SplittableRandom. seed)
            start (world/start seed {:stock (.nextInt rng 12) :store (.nextInt rng 5)})]
        (loop [before start remaining 60]
          (when (pos? remaining)
            (let [action (actions (.nextInt rng (count actions)))
                  [after event] (world/act before action)]
              (is (and (= (total start) (total after))
                       (nat-int? (:stock after)) (nat-int? (:store after))
                       (= (:changed? event) (not= before after))))
              (recur after (dec remaining)))))))))

(defn- readings [w n]
  (mapv #(world/sense w %) (range n)))

(deftest only-condition-and-seed-affect-readings
  (let [empty (world/start 42 {:stock 0})
        full (world/start 42 {:stock 17 :store 9})
        cues (readings empty 256)]
    (is (= [:above-empty :above-carrying :below-empty :below-carrying] world/observation-order))
    (is (= cues (readings full 256) (readings (world/start 42) 256)))
    (is (= cues (readings (assoc full :map :elsewhere :position [7 9]) 256)))
    (is (every? #(and (integer? %) (<= 0 % 3)) cues))
    (is (not= cues (readings (world/start 43) 256)))
    (is (= (readings full 256) (readings (first (world/act full :inspect)) 256)))))

(deftest noisy-cues-follow-the-declared-law
  (let [n 22000
        start (world/start 17)
        loaded (first (world/act start :work))
        below (first (world/act loaded :tend))
        fed (first (world/act below :work))]
    (doseq [w [start loaded below fed]
            :let [truth (world/condition w)
                  counts (frequencies (readings w n))]
            cue (range 4)]
      (let [expected (if (= truth cue) 8/11 1/11)
            observed (/ (get counts cue 0) n)]
        (is (< (abs (- observed expected)) 1/100)
            (str "condition " truth ", cue " cue ", observed " (double observed)))))))
