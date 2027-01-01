(ns ants.a1.settings
  "Alice's measured slider positions and their effects on the counted model."
  (:require [ants.worker.settings :as settings]))

(defn- set-diagonal [config value]
  (update-in config [:common :counts :a]
             (fn [rows] (mapv #(assoc %1 %2 value) rows (range)))))

;; D-ANT-A1-SET-1, Seed 24 measured traces. Each comment names the
;; non-default probe rows. Each entry also includes the default row.
(def registry
  [;; stop 0, 1/16, 3/16, 1/4
   {:key "stop" :id "stop" :label "When to stop local work"
    :default 1/8 :positions [0 1/16 1/8 3/16 1/4]
    :sentence "A higher bound lets Alice stop sooner, sometimes before she picks up a crumb."
    :apply #(assoc-in %1 [:lower :stop-test :bound] %2)}

   ;; beta 1/2, 2
   {:key "β.prior" :id "β0" :label "Starting policy temperature"
    :default 1 :positions [1/2 1 2]
    :sentence "At twice the starting temperature Alice inspected three times in round two on seed 24."
    :apply #(assoc-in %1 [:common :beta-prior] %2)}

   ;; a 4, 12
   {:key "a.diagonal" :id "a" :label "Trust in matching cues"
    :default 8 :positions [4 8 12]
    :sentence "With stronger trust in matching cues Alice stopped twice at the first reading on seed 24."
    :apply set-diagonal}

   ;; cu 4, 12
   {:key "c.upper.below-carrying" :id "c" :label "Preference for carrying food below ground"
    :default 8 :positions [4 8 12]
    :sentence "On seed 24 Alice delivered a crumb in round one at 4 and waited until round two at 12."
    :apply #(assoc-in %1 [:upper :counts :c 3] %2)}

   ;; cl 3
   {:key "c.lower.above-carrying" :id "c" :label "Preference for carrying food above ground"
    :default 6 :positions [3 6]
    :sentence "At 3 Alice inspected instead of working on the next-to-last action of round three on seed 24."
    :apply #(assoc-in %1 [:lower :counts :c 1] %2)}

   ;; du 8
   {:key "d.upper.above-empty" :id "d" :label "Starting belief that Alice is above ground and empty-jawed"
    :default 4 :positions [4 8]
    :sentence "At 8 Alice skipped the opening work and delivered a crumb in round one on seed 24."
    :apply #(assoc-in %1 [:upper :counts :d 0] %2)}

   ;; e 1, 5
   {:key "e.01" :id "e" :label "Habit weight for forage then tend, and inspect then work"
    :default 3 :positions [1 3 5]
    :sentence "At 1 Alice chose tend twice in the first round on seed 24."
    :apply #(assoc-in %1 [:common :counts :e 1] %2)}

   ;; eta-e 0
   {:key "η.e" :id "η" :label "Rate of habit learning"
    :default 1/4 :positions [0 1/4]
    :sentence "With habit learning at zero Alice began round five by inspecting instead of working on seed 24."
    :apply #(assoc-in %1 [:common :rates :eta-e] %2)}])

(defn effective [default-config fields]
  (settings/effective registry default-config fields))
