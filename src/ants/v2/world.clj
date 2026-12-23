(ns ants.v2.world
  "Two tiles and one food item. No dependency on the ant's model or engine."
  (:import [java.util SplittableRandom]))

(def observation-order [:home-cue :food-cue :cargo-cue :delivery-cue])
(def action-order [:forage :return])

(defn start [seed]
  {:seed seed :t 0 :tile :home :cargo? false :delivered? false})

(defn- random-at [{:keys [seed t]} salt]
  (SplittableRandom. (unchecked-add (long seed) (long (+ (* 2 t) salt)))))

(defn observe
  "Return only a discrete cue index. Reobserving the same tick is pure."
  [{:keys [tile cargo? delivered?] :as world}]
  (let [cue (cond delivered? 3 cargo? 2 (= tile :food) 1 :else 0)
        rng (random-at world 0)]
    (if (< (.nextInt rng 20) 3)
      (mod (+ cue 1 (.nextInt rng 3)) (count observation-order))
      cue)))

(defn enact
  "Apply an explicit action, return the next hidden world and a trace effect."
  [{:keys [tile cargo? delivered?] :as world} action]
  (let [[after effect]
        (cond
          (= action :forage)
          (cond
            delivered? [(assoc world :tile :food :delivered? false) :left-after-delivery]
            cargo? [world :kept-cargo]
            (and (= tile :home) (zero? (.nextInt (random-at world 1) 8)))
            [(assoc world :tile :food) :pickup-missed]
            :else [(assoc world :tile :food :cargo? true) :picked-up])
          (= action :return)
          (cond
            delivered? [world :kept-delivery]
            cargo? [(assoc world :tile :home :cargo? false :delivered? true) :delivered-food]
            :else [(assoc world :tile :home) :returned-empty])
          :else (throw (ex-info "Unknown world action" {:action action})))]
    {:world (update after :t inc) :effect effect}))
