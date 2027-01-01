(ns ants.worker.board-view
  "A display frame with no dependency on the world, engine or transport."
  (:require [clojure.string :as str]))

(defn- pair? [p]
  (and (vector? p) (= 2 (count p)) (every? integer? p)))

(defn- direction? [p]
  (and (pair? p) (every? #{-1 0 1} p) (not= [0 0] p)))

(defn- label? [x]
  (and (string? x) (not (str/blank? x))))

(defn valid?
  "Check the entire frame before drawing anything. Ants may share a cell."
  [{:keys [width height home food marks ants round] :as frame}]
  (letfn [(inside? [p]
            (and (pair? p) (<= 0 (first p) (dec width)) (<= 0 (second p) (dec height))))
          (entries? [rows key-fn check]
            (and (vector? rows)
                 (every? #(and (map? %) (inside? (:cell %)) (check %)) rows)
                 (= (count rows) (count (set (map key-fn rows))))))]
    (and (map? frame) (pos-int? width) (pos-int? height) (nat-int? round)
         (inside? home)
         (entries? food :cell #(nat-int? (:stock %)))
         (entries? marks :cell
                   (fn [{:keys [cell arrow strength]}]
                     (and (direction? arrow) (inside? (mapv + cell arrow))
                          (number? strength) (< 0 strength) (<= strength 1))))
         (entries? ants :name
                   (fn [{:keys [name cargo heading action]}]
                     (and (label? name) (boolean? cargo) (direction? heading)
                          (or (nil? action) (label? action))))))))

(defn focal-name [frame selected]
  (let [names (mapv :name (:ants frame))]
    (or (some #{selected} names) (some #{"Alice"} names) (first names))))

(defn- overlaps? [[x y w h] [left top width height]]
  (and (< x (+ left width 3)) (< left (+ x w 3))
       (< y (+ top height 3)) (< top (+ y h 3))))

(defn label-box
  "Place a name near the cell without covering another name or a landmark.
  In a crowded board the label can extend below the grid, still linked to it."
  [[width height] [cx cy] [w h] occupied]
  (let [xs (into #{0 (- width w) (- cx (/ w 2))}
                 (mapcat (fn [[x _ bw _]] [(- x w 3) (+ x bw 3)]) occupied))
        ys (into #{0 (- height h) (- cy (/ h 2))}
                 (mapcat (fn [[_ y _ bh]] [(- y h 3) (+ y bh 3)]) occupied))
        distance (fn [[x y]]
                   (let [dx (- (+ x (/ w 2)) cx)
                         dy (- (+ y (/ h 2)) cy)]
                     (+ (* dx dx) (* dy dy))))
        candidates (for [x xs :when (<= 0 x (- width w))
                         y ys :when (<= 0 y (- height h))]
                     [x y w h])]
    (or (first (remove #(some (partial overlaps? %) occupied)
                       (sort-by (juxt distance second first) candidates)))
        [0 (+ 3 (reduce max height (map (fn [[_ y _ bh]] (+ y bh)) occupied))) w h])))
