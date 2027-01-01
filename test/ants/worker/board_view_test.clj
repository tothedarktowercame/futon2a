(ns ants.worker.board-view-test
  (:require [ants.worker.board-fixture :as fixture]
            [ants.worker.board-view :as view]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]))

(deftest scripted-frames-survive-json
  (let [{:keys [small large invalid] :as data} (fixture/fixtures)]
    (is (= data (json/read-str (json/write-str data) :key-fn keyword)))
    (doseq [[frames size names] [[small 7 #{"Alice" "Anna"}]
                                 [large 15 #{"Alice" "Anna" "Amelia" "Ava" "Aurora" "Abigail"}]]]
      (is (every? view/valid? frames))
      (is (= (range (count frames)) (map :round frames)))
      (is (every? #(= [size size] [(:width %) (:height %)]) frames))
      (is (every? #(= names (set (map :name (:ants %)))) frames))
      (is (= "Alice" (view/focal-name (first frames) nil)))
      (is (= "Anna" (view/focal-name (last frames) "Anna")))
      (is (= "Alice" (view/focal-name (first frames) "Unknown"))))
    (is (not (view/valid? (first invalid))))))

(deftest pickup-and-mark-age-are-world-results
  (let [{:keys [small large]} (fixture/fixtures)
        workers (:ants (second small))]
    (is (apply = (map :cell workers)))
    (is (= [false true] (mapv :cargo workers)))
    (is (= 0 (:stock (first (filter #(= [3 4] (:cell %)) (:food (second small)))))))
    (is (= {:cell [3 3] :arrow [0 1] :strength 0.875} (first (:marks (nth small 2)))))
    (is (= 0.75 (get-in small [3 :marks 0 :strength])))
    (is (= 2 (count (filter :cargo (:ants (nth large 3))))))
    (is (= [{:cell [5 9] :arrow [-1 1] :strength 0.875}]
           (:marks (nth large 4))))
    (is (= ["Anna" "Abigail"] (mapv :name (filter :cargo (:ants (nth large 4))))))
    (is (nil? (get-in large [4 :ants 1 :action])))))

(deftest rectangular-boards-and-crowded-labels
  (let [frame (first (:small (fixture/fixtures)))]
    (is (view/valid? (assoc frame :width 12 :ants [])))
    (is (view/valid? (assoc frame :width 12 :ants
                            (mapv #(assoc (first (:ants frame)) :name (str "Ant " %))
                                  (range 12))))))
  (let [first-box (view/label-box [100 60] [50 30] [80 24] [])
        second-box (view/label-box [100 60] [50 30] [80 24] [first-box])]
    (is (= [10 18 80 24] first-box))
    (is (>= (second second-box) 60))))

(deftest rejects-malformed-frames
  (let [frame (nth (:small (fixture/fixtures)) 2)]
    (doseq [bad [nil (dissoc frame :ants) (assoc frame :width 0)
                 (assoc frame :round -1) (assoc frame :home [3 7])
                 (assoc-in frame [:food 0 :stock] -1)
                 (assoc-in frame [:marks 0 :strength] 1.1)
                 (assoc-in frame [:marks 0 :arrow] [0 0])
                 (assoc-in frame [:ants 0 :name] "Alice")
                 (assoc-in frame [:ants 0 :cargo] 0)
                 (assoc-in frame [:ants 0 :heading] [1 2])
                 (assoc-in frame [:ants 0 :action] "")]]
      (is (not (view/valid? bad))))))
