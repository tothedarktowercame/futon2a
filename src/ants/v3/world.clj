(ns ants.v3.world
  "Seeded room layout, command effects and a noisy text sensor. No model or engine."
  (:import [java.util SplittableRandom]))

(def ^:private rooms (vec (for [y (range 3) x (range 3)] [x y])))
(def ^:private directions {:north [0 -1] :south [0 1] :east [1 0] :west [-1 0]})

(defn- adjacent? [[x y] [u v]]
  (= 1 (+ (abs (- x u)) (abs (- y v)))))

(defn- edges [cells]
  (vec (for [[i a] (map-indexed vector cells)
             b (subvec cells (inc i))
             :when (adjacent? a b)]
         #{a b})))

(defn- reachable [passages start]
  (loop [pending [start] seen #{start}]
    (if-let [room (peek pending)]
      (let [next-rooms (into #{} (comp (filter #(contains? % room))
                                      (mapcat seq) (remove seen)) passages)]
        (recur (into (pop pending) next-rooms) (into seen next-rooms)))
      seen)))

(defn- choose [^SplittableRandom rng xs]
  (nth xs (.nextInt rng (count xs))))

(defn new-world
  "Randomize food, nest and key without replacement. Leave only one entrance
  to food, and remove one further edge without disconnecting the open rooms."
  [seed]
  (let [rng (SplittableRandom. (long seed))
        food-room (choose rng rooms)
        open (filterv #(not= food-room %) rooms)
        nest (choose rng open)
        key-room (choose rng (filterv #(not= nest %) open))
        door #{food-room (choose rng (filterv #(adjacent? food-room %) open))}
        open-edges (edges open)
        all-open (set open-edges)
        removable (filterv #(= (set open) (reachable (disj all-open %) nest)) open-edges)
        wall (choose rng removable)]
    {:seed seed :room nest :nest nest :food-room food-room
     :door door :door-open? false :passages (disj all-open wall)
     :items {:key key-room :food food-room} :holding nil
     :last-effect nil :delivered? false}))

(defn done?
  "Return the completion reason, or nil while food has not reached the nest."
  [world]
  (when (:delivered? world) :delivered))

(defn- traversable? [{:keys [passages door door-open?]} edge]
  (or (contains? passages edge) (and door-open? (= door edge))))

(defn- finish-effect [world effect]
  {:world (assoc world :last-effect effect) :effect effect})

(defn enact
  "Apply a keyword command. Refusals leave the physical world unchanged and
  record the effect for the text sensor. Food is delivered on arrival at the nest."
  [{:keys [room nest door door-open? holding items] :as world} command]
  (cond
    (done? world) {:world world :effect :already-delivered}
    (contains? directions command)
    (let [destination (mapv + room (directions command))
          edge #{room destination}]
      (cond
        (traversable? world edge)
        (if (and (= :food holding) (= nest destination))
          (finish-effect (assoc world :room destination :holding nil :delivered? true) :delivered-food)
          (finish-effect (assoc world :room destination) :moved))
        (= door edge) (finish-effect world :door-locked)
        :else (finish-effect world :blocked)))

    (= :unlock command)
    (cond
      (not (contains? door room)) (finish-effect world :not-at-door)
      door-open? (finish-effect world :already-open)
      (not= :key holding) (finish-effect world :key-required)
      :else (finish-effect (assoc world :door-open? true) :unlocked))

    (= :take command)
    (if holding
      (finish-effect world :hands-full)
      ;; If the key was dropped on the food, take the food first.
      (if-let [item (some #(when (= room (items %)) %) [:food :key])]
        (finish-effect (-> world (assoc :holding item) (assoc-in [:items item] nil))
                       (if (= item :food) :took-food :took-key))
        (finish-effect world :nothing-to-take)))

    (= :drop command)
    (if holding
      (finish-effect (-> world (assoc :holding nil) (assoc-in [:items holding] room))
                     (if (= holding :food) :dropped-food :dropped-key))
      (finish-effect world :nothing-to-drop))

    :else (throw (ex-info "Unknown room command" {:command command}))))

(def noise
  "The truthful cue has weight correct/out-of; the remaining mass is uniform
  over other cues in cue-order (each is 1/40 with this seven-cue sensor)."
  {:correct 17 :out-of 20})

(def cue-order [:nest-here :food-here :food-scent :key-here :locked-door :blocked :nothing])

(def cue-sentences
  {:nest-here "You are at the nest."
   :food-here "There is food here."
   :food-scent "You smell food nearby."
   :key-here "A key lies here."
   :locked-door "A locked door bars the way."
   :blocked "You cannot do that here."
   :nothing "You notice nothing unusual."})

(defn true-cue
  "Noise-free sensor cue, for inspecting the world and calibrating the sensor.
  A refusal takes precedence over room cues. Otherwise show loose food, loose
  key, a nearby locked door, the nest, or scent through a traversable edge."
  [{:keys [room nest door door-open? items last-effect] :as world}]
  (let [{:keys [food key]} items]
    (cond
      (= :door-locked last-effect) :locked-door
      (#{:blocked :not-at-door :already-open :key-required :hands-full
         :nothing-to-take :nothing-to-drop} last-effect) :blocked
      (= room food) :food-here
      (= room key) :key-here
      (and (not door-open?) (contains? door room)) :locked-door
      (= room nest) :nest-here
      (and food (adjacent? room food) (traversable? world #{room food})) :food-scent
      :else :nothing)))

(defn describe
  "Return one noisy English reply. Seed and rng-step determine the draw;
  calling twice for the same world and step does not advance an RNG."
  [world rng-step]
  (let [truth (true-cue world)
        rng (SplittableRandom. (unchecked-add (bit-xor (long (:seed world)) 600428517)
                                              (unchecked-multiply (long rng-step) -7046029254386353131)))
        {:keys [correct out-of]} noise
        cue (if (< (.nextInt rng out-of) correct)
              truth
              (choose rng (filterv #(not= truth %) cue-order)))]
    (cue-sentences cue)))
