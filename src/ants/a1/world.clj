(ns ants.a1.world
  "Alice works at a surface patch and a nursery joined by a shaft."
  (:import [java.util SplittableRandom]))

(def upper-actions [:forage :tend])
(def lower-actions [:inspect :work])
(def observation-order [:above-empty :above-carrying :below-empty :below-carrying])

(def default-config
  "Provisional starting stocks and relative weights for the true and each other cue."
  {:stock 8 :store 0 :true-weight 8 :other-weight 1})

(defn start
  "Start Alice empty-handed at the surface patch."
  ([seed] (start seed {}))
  ([seed options]
   (let [{:keys [stock store true-weight other-weight] :as config} (merge default-config options)]
     (when-not (and (nat-int? stock) (nat-int? store)
                    (pos-int? true-weight) (pos-int? other-weight))
       (throw (ex-info "Invalid food quantity or sensor weight" {:config config})))
     {:seed seed :config config :ant :alice :at :above :cargo false
      :stock stock :store store})))

(defn condition
  "The ant's own floor and cargo, in observation order."
  [{:keys [at cargo]}]
  (case at
    :above (if cargo 1 0)
    :below (if cargo 3 2)))

(defn- draw-cue [truth true-weight other-weight seed reading]
  (let [rng (SplittableRandom. (unchecked-add (long seed) (long reading)))
        alternatives (dec (count observation-order))
        ticket (.nextLong rng (+ true-weight (* alternatives other-weight)))]
    (if (< ticket true-weight)
      truth
      (mod (+ truth 1 (quot (- ticket true-weight) other-weight)) (count observation-order)))))

(defn sense
  "Return only the cue index. Number readings from zero, including repeated inspections."
  [{:keys [seed config] :as world} reading]
  (draw-cue (condition world) (:true-weight config) (:other-weight config) seed reading))

(defn- work [{:keys [at cargo stock] :as world}]
  (case at
    :above (cond
             cargo [world :already-carrying]
             (zero? stock) [world :empty-patch]
             :else [(-> world (update :stock dec) (assoc :cargo true)) :picked-up])
    :below (if cargo
             [(-> world (update :store inc) (assoc :cargo false)) :deposited]
             [world :empty-jaws])))

(defn act
  "Apply one explicit action and return [world event]. Only work transfers a crumb."
  [world action]
  (let [from (:at world)
        [after effect] (case action
                         :forage [(assoc world :at :above) :forage]
                         :tend [(assoc world :at :below) :tend]
                         :inspect [world :inspected]
                         :work (work world)
                         (throw (ex-info "Unknown world action" {:action action})))
        to (:at after)]
    [after {:ant (:ant world) :action action :from from :to to
            :crossed-shaft (not= from to) :pickup (= effect :picked-up)
            :deposit (= effect :deposited) :effect effect :changed? (not= world after)}]))
