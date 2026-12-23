(ns ants.v3.world-test
  (:require [ants.v3.inspect :as inspect]
            [ants.v3.reader :as reader]
            [ants.v3.world :as world]
            [clojure.test :refer [deftest is testing]]))

(def moves [:north :south :east :west])
(def grid (set (for [x (range 3) y (range 3)] [x y])))

(defn- travel [state commands]
  (reduce #(:world (world/enact %1 %2)) state commands))

(defn- paths-from [state]
  ;; Discover reachability by issuing moves, not by trusting the layout's
  ;; passage list or the generation-time connectivity check.
  (loop [stack [[state []]] paths {(:room state) []}]
    (if-let [[s path] (peek stack)]
      (let [next-states (for [move moves
                              :let [{n :world effect :effect} (world/enact s move)]
                              :when (and (= :moved effect) (not (contains? paths (:room n))))]
                          [n (conj path move)])]
        (recur (into (pop stack) next-states)
               (into paths (map (fn [[n p]] [(:room n) p])) next-states)))
      paths)))

(defn- visit [state room]
  (travel state (get (paths-from state) room)))

(defn key-room-census []
  (into (sorted-map) (frequencies (map #(get-in (world/new-world %) [:items :key]) (range 200)))))

(deftest placement-connectivity-and-key-census
  (doseq [seed (range 200)
          :let [{:keys [nest door food-room] :as state} (world/new-world seed)
                key-room (get-in state [:items :key])
                open (disj grid food-room)
                endpoint (first (disj door food-room))
                paths (paths-from state)
                key-held (travel state (conj (get paths key-room) :take))
                at-door (visit key-held endpoint)
                opened (travel at-door [:unlock])]]
    (testing (str "seed " seed)
      (is (open key-room))
      (is (not= nest key-room))
      (is (= open (set (keys paths))) "food absent, all eight open rooms reachable")
      (is (= 1 (count (filter #(= :door-locked (:effect (world/enact at-door %))) moves))))
      (is (some (fn [[a b]]
                  (and (= 1 (+ (abs (- (first a) (first b))) (abs (- (second a) (second b)))))
                       (not (contains? (:passages state) #{a b}))))
                (for [a open b open] [a b])) "an interior wall between open rooms")
      (is (= grid (set (keys (paths-from opened)))) "unlocking makes food reachable")))
  ;; The seed interval is fixed. This is a coarse check against selection bias,
  ;; not a replacement for drawing a bounded uniform index in new-world.
  (let [census (key-room-census)]
    (is (= grid (set (keys census))))
    (is (every? #(<= 9 % 37) (vals census)))))

(deftest door-carry-and-delivery
  ;; Seed 0: start [1 0], key [0 0], door approached from [1 1], food [1 2].
  (let [start (world/new-world 0)
        near (travel start [:south])
        refused (world/enact near :unlock)
        held (travel start [:west :take])
        away (world/enact held :unlock)
        opened (travel held [:east :south :unlock])
        with-key-at-food (travel opened [:south])
        hands-full (world/enact with-key-at-food :take)
        with-food (travel with-key-at-food [:drop :take])
        before-delivery (travel with-food [:north])
        delivered (world/enact before-delivery :north)]
    (is (= :key-required (:effect refused)))
    (is (= near (assoc (:world refused) :last-effect (:last-effect near))))
    (is (= :blocked (world/true-cue (:world refused))))
    (is (= :not-at-door (:effect away)))
    (is (= held (assoc (:world away) :last-effect (:last-effect held))))
    (is (= :blocked (world/true-cue (:world away))))
    (is (= :door-locked (:effect (world/enact near :south))))
    (is (= :unlocked (:last-effect opened)))
    (is (= :key (:holding with-key-at-food)))
    (is (= :hands-full (:effect hands-full)))
    (is (= with-key-at-food (assoc (:world hands-full) :last-effect (:last-effect with-key-at-food))))
    (is (= :food (:holding with-food)))
    (is (= (:food-room start) (get-in with-food [:items :key])))
    (is (:door-open? before-delivery) "the door stays open without the carried key")
    (is (nil? (world/done? before-delivery)))
    (is (= :delivered-food (:effect delivered)))
    (is (= :delivered (world/done? (:world delivered))))
    (is (= {:world (:world delivered) :effect :already-delivered}
           (world/enact (:world delivered) :south)))
    (let [{:keys [trace termination moves]}
          (inspect/play 0 [:west :take :east :south :unlock :south :drop :take :north :north :south])]
      (is (= :delivered termination))
      (is (= 10 moves (count trace)))
      (is (= :delivered-food (:effect (peek trace)))))))

(deftest deterministic-trace
  (let [a (pr-str (inspect/play 42 inspect/commands))
        b (pr-str (inspect/play 42 inspect/commands))]
    (is (= (seq (.getBytes a "UTF-8")) (seq (.getBytes b "UTF-8")))))
  (let [{:keys [trace termination moves]} (inspect/play 42 inspect/commands)]
    (is (= :budget-exhausted termination))
    (is (= (count inspect/commands) moves (count trace)))
    (is (every? #(= reader/reader-version (:reader-version %)) trace))))

(def ^:private paraphrases
  {"The nest is right here." :nest-here
   "You made it back to the nest." :nest-here
   "A morsel of food sits on the ground." :food-here
   "Food must be close; you can smell it." :food-scent
   "There is a key at your feet." :key-here
   "The door is locked." :locked-door
   "A wall stops you from going that way." :blocked
   "Nothing in this room catches your attention." :nothing})

(deftest exact-table-and-no-silent-nothing
  (is (= :ants.v3/reader-v1 reader/reader-version))
  (is (= (set world/cue-order) (set (keys world/cue-sentences))))
  (doseq [[cue sentence] world/cue-sentences]
    (is (= cue (reader/read-reply sentence)) sentence))
  (doseq [[text intended] paraphrases]
    (is (not (contains? reader/reply-table text)))
    (is (contains? #{intended {:status :unread :text text}} (reader/read-reply text))))
  ;; Change the real sensor writer, not the reader. On a truthful :nothing
  ;; draw the new wording must remain missing data until declared in a version.
  (let [quiet (travel (world/new-world 0) [:east])
        step (first (filter #(= :nothing (reader/read-reply (world/describe quiet %))) (range 100)))
        text "Nothing of interest seems to be here today."]
    (is (= :nothing (world/true-cue quiet)))
    (is (some? step))
    (with-redefs [world/cue-sentences (assoc world/cue-sentences :nothing text)]
      (let [sentence (world/describe quiet step)]
        (is (= text sentence))
        (is (= {:status :unread :text text} (reader/read-reply sentence)))))))

(def ^:private draw-count 10000)

(defn confusion-census []
  (let [start (world/new-world 0)
        open (travel start [:west :take :east :south :unlock])
        states {:nest-here start
                :food-here (travel open [:south])
                :food-scent open
                :key-here (travel start [:west])
                :locked-door (travel start [:south])
                :blocked (travel start [:north])
                :nothing (travel start [:east])}]
    {:truths (into {} (map (fn [[k s]] [k (world/true-cue s)])) states)
     :counts (frequencies (for [step (range draw-count)
                                :let [truth (nth world/cue-order (mod step (count world/cue-order)))
                                      observed (reader/read-reply (world/describe (states truth) step))]]
                            [truth observed]))}))

(defn- within-binomial-bound? [n p observed]
  ;; Binomial Bernstein bound, two-sided with union over 49 cells plus pooled
  ;; accuracy: x=log(2*50/.01), |X-np| <= sqrt(2np(1-p)x) + (2/3)x.
  (let [x (Math/log (/ (* 2 50) 0.01))
        limit (+ (Math/sqrt (* 2 n p (- 1 p) x)) (* 2/3 x))]
    (<= (abs (- observed (* n p))) limit)))

(deftest noise-confusion
  (let [{:keys [truths counts]} (confusion-census)
        cues world/cue-order
        pairs (set (for [truth cues observed cues] [truth observed]))
        correct (reduce + (map #(get counts [% %] 0) cues))]
    (is (= {:correct 17 :out-of 20} world/noise))
    (is (= (zipmap cues cues) truths))
    (is (= pairs (set (keys counts))) "every cell present, no unread sensor output")
    (is (= draw-count (reduce + (vals counts))))
    (is (within-binomial-bound? draw-count 17/20 correct) (str "pooled correct=" correct))
    (doseq [truth cues observed cues
            :let [n (reduce + (map #(get counts [truth %] 0) cues))
                  p (if (= truth observed) 17/20 1/40)
                  actual (get counts [truth observed] 0)]]
      (is (within-binomial-bound? n p actual) (str truth " -> " observed ": " actual "/" n)))))
