(ns ants.board.world
  "A seeded grid with explicit actions and no inference dependencies."
  (:import [java.util SplittableRandom]))

(def action-order [:exploit :explore :follow :return])
(def observation-order [:home :open :food :trail
                        :loaded-home :loaded-open :loaded-food :loaded-trail])

(def default-config
  {:size [7 7] :home [3 3] :near [3 4] :near-stock 1
   :rich-count 3 :rich-stock 8 :rich-distance 3 :mark-lifetime 8
   ;; The order of the draws is part of the seeded board.
   :names [:anna :alice :amelia :ava :aurora :abigail] :ant-count 2})

(def ^:private directions
  [[0 -1] [1 -1] [1 0] [1 1] [0 1] [-1 1] [-1 0] [-1 -1]])

(defn- in-bounds? [size p]
  (and (vector? p) (= 2 (count p))
       (every? integer? p)
       (every? true? (map #(<= 0 %1 (dec %2)) p size))))

(defn- require-valid [valid? field value]
  (when-not valid?
    (throw (ex-info "Invalid board setting" {:field field :value value}))))

(defn- settings [options]
  (let [{:keys [size names ant-count near-stock rich-stock rich-count
                rich-distance mark-lifetime] :as config} (merge default-config options)]
    (require-valid (and (vector? size) (= 2 (count size))
                        (every? #(and (int? %) (>= % 3)) size)) :size size)
    (require-valid (and (vector? names) (every? some? names) (apply distinct? names)) :names names)
    (let [home (get options :home (mapv #(quot % 2) size))
          n (if (and (contains? options :names) (not (contains? options :ant-count)))
              (count names) ant-count)]
      (require-valid (in-bounds? size home) :home home)
      (require-valid (pos-int? mark-lifetime) :mark-lifetime mark-lifetime)
      (require-valid (and (pos-int? n) (<= n (count names))) :ant-count n)
      (require-valid (nat-int? near-stock) :near-stock near-stock)
      (require-valid (pos-int? rich-stock) :rich-stock rich-stock)
      (require-valid (nat-int? rich-count) :rich-count rich-count)
      (require-valid (and (int? rich-distance) (>= rich-distance 2)) :rich-distance rich-distance)
      (let [near (get options :near (update home 1 inc))]
        (require-valid (and (in-bounds? size near)
                            (some #{(mapv - near home)} directions)) :near near)
        (assoc config :home home :near near :ant-count n)))))

(defn board
  "Create a world from a signed long seed and optional overrides of default-config.

  A custom roster supplies its own size unless :ant-count selects a prefix.
  With a new size, home defaults to the centre and the near patch one step south.
  Rich sites are sampled without replacement on the remaining rays.
  Then the same generator shuffles the headings. Workers take them in roster
  order, repeating the shuffled order only after every heading has been used."
  ([seed] (board seed {}))
  ([seed options]
   (let [{:keys [size home near near-stock rich-count rich-stock rich-distance
                 names ant-count] :as config} (settings options)
         rng (SplittableRandom. seed)
         near-direction (mapv - near home)
         headings (vec (filter #(and (not= near-direction %)
                                     (in-bounds? size (mapv + home %))) directions))
         sites (for [dir headings
                     :let [site (mapv + home (mapv #(* rich-distance %) dir))]
                     :when (in-bounds? size site)]
                 [(.nextLong rng) site])
         rich (set (map second (take rich-count (sort-by first sites))))
         shuffled (loop [dirs headings i (dec (count headings))]
                    (if (zero? i)
                      dirs
                      (let [j (.nextInt rng (inc i))]
                        (recur (assoc dirs i (dirs j) j (dirs i)) (dec i)))))]
     (require-valid (= rich-count (count rich)) :rich-count rich-count)
     {:seed seed :config config :home home :round 0 :rich rich
      :stocks (assoc (zipmap rich (repeat rich-stock)) near near-stock)
      :workers (into {} (for [[ant dir] (map vector (take ant-count names) (cycle shuffled))]
                          [ant {:at home :cargo false
                                :dir dir
                                :visits {home 1}}]))
      :marks {} :delivered {}})))

(defn- worker [world ant]
  (or (get-in world [:workers ant])
      (throw (ex-info "Unknown worker" {:ant ant}))))

(defn cue-priority
  "The world sensor gives a mark priority over home, then food, then open ground."
  [world at]
  (cond
    (contains? (:marks world) at) 3
    (= at (:home world)) 0
    (pos? (get-in world [:stocks at] 0)) 2
    :else 1))

(defn sense
  "The world sensor adds four to the terrain cue when the worker carries food."
  [world ant]
  (let [{:keys [at cargo]} (worker world ant)]
    (+ (if cargo 4 0) (cue-priority world at))))

(defn return-home
  "The world moves a returning worker one step toward home on each displaced axis."
  [world at]
  (mapv + at (mapv compare (:home world) at)))

(defn exploit
  "The world sends an exploiting worker to the near patch from home and homeward elsewhere."
  [world at]
  (if (= at (:home world)) (get-in world [:config :near]) (return-home world at)))

(defn reverse-at-edge
  "The world reverses the entire heading when a forward step would leave the board."
  [world at dir]
  (let [forward (mapv + at dir)]
    (if (in-bounds? (get-in world [:config :size]) forward)
      forward
      (mapv - at dir))))

(defn explore
  "The world moves an exploring worker one cell along its heading, reversing at an edge."
  [world at dir]
  (reverse-at-edge world at dir))

(defn follow
  "The world follows the arrow underfoot or steps homeward if there is no arrow."
  [world at]
  (or (get-in world [:marks at :toward]) (return-home world at)))

(defn update-heading
  "The world adopts the actual displacement as the heading after a moving explore or follow."
  [world ant action from to]
  (if (and (#{:explore :follow} action) (not= from to))
    (assoc-in world [:workers ant :dir] (mapv - to from))
    world))

(defn pickup
  "The world automatically gives an empty worker one crumb from a stocked destination."
  [world ant]
  (let [{:keys [at cargo]} (worker world ant)]
    (if (and (not cargo) (pos? (get-in world [:stocks at] 0)))
      (-> world (update-in [:stocks at] dec) (assoc-in [:workers ant :cargo] true))
      world)))

(defn deposit
  "The world automatically deposits a carried crumb when the worker reaches home."
  [world ant]
  (let [{:keys [at cargo]} (worker world ant)]
    (if (and cargo (= at (:home world)))
      (-> world (assoc-in [:workers ant :cargo] false)
          (update-in [:delivered ant] (fnil inc 0)))
      world)))

(defn mark-return
  "The world replaces the destination mark with an arrow toward the departure cell only on a moving loaded return."
  [world action loaded? from to]
  (if (and (= action :return) loaded? (not= from to))
    (assoc-in world [:marks to] {:toward from :life (get-in world [:config :mark-lifetime])})
    world))

(defn tick
  "The world ages each mark once per round and removes it when its lifetime reaches zero."
  [world]
  (-> world
      (update :round inc)
      (update :marks (fn [marks]
                       (into {} (for [[cell mark] marks :when (> (:life mark) 1)]
                                  [cell (update mark :life dec)]))))))

(def rules
  "Rule names and sentences for the viewer, in display order."
  (mapv (fn [rule] (select-keys (meta rule) [:name :doc]))
        [#'exploit #'explore #'reverse-at-edge #'follow #'return-home #'update-heading
         #'pickup #'deposit #'mark-return #'tick #'cue-priority #'sense]))

(defn act
  "Apply one action keyword or action-order index and return [world event] without aging marks."
  ([world ant action] (act world ant action true))
  ([world ant action mark?]
   (let [{:keys [at cargo dir]} (worker world ant)
         chosen (if (integer? action) (get action-order action) action)
         to (case chosen
              :exploit (exploit world at)
              :explore (explore world at dir)
              :follow (follow world at)
              :return (return-home world at)
              (throw (ex-info "Unknown board action" {:action action})))
         moved (-> world
                   (assoc-in [:workers ant :at] to)
                   (update-in [:workers ant :visits to] (fnil inc 0))
                   (update-heading ant chosen at to))
         collected (pickup moved ant)
         delivered (deposit collected ant)
         next-world (if mark? (mark-return delivered chosen cargo at to) delivered)]
     [next-world {:from at :to to :pickup (not= (:stocks moved) (:stocks collected))
                  :delivery (not= (:delivered collected) (:delivered delivered))
                  :mark (boolean (and mark? cargo (= chosen :return) (not= at to)))}])))

(defn cues
  "Return each worker's current cue index."
  [world]
  (into {} (for [ant (keys (:workers world))] [ant (sense world ant)])))

(defn play-round
  "Apply ordered [ant action] pairs, then fade marks once and return the world and all current cues."
  [world pairs]
  (let [next-world (tick (reduce (fn [w [ant action]] (first (act w ant action))) world pairs))]
    {:world next-world :cues (cues next-world)}))

(defn play
  "Start a seeded board and play one ordered round."
  ([seed pairs] (play seed {} pairs))
  ([seed options pairs] (play-round (board seed options) pairs)))
