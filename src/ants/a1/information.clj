(ns ants.a1.information
  "Display-only state information for the scored suffix of each recorded policy.
  The engine scores risk plus ambiguity minus parameter novelty. The display
  makes the state information inside the first two terms visible."
  (:require [ants.a1.world :as world]
            [futon2.aif.generic.belief :as belief]
            [futon2.aif.generic.transcendental :as real]))

(def ^:private fuel 8)
(def ^:private zero-interval {:lo 0 :hi 0})

(defn- sum [intervals]
  (reduce real/add-interval zero-interval intervals))

(defn- display [interval]
  (assoc interval :display-midpoint (double (/ (+ (:lo interval) (:hi interval)) 2))))

(defn- cross-entropy [outcomes preferences]
  (sum (map (fn [q c]
              (if (zero? q)
                zero-interval
                (real/negate-interval (real/scale-interval q (real/ln-interval fuel c)))))
            outcomes preferences)))

(defn- information [rows entropies states outcomes]
  (let [active (keep-indexed (fn [i mass] (when (pos? mass) (rows i))) states)]
    ;; A point state or identical rows on the support give the very same
    ;; distribution before and after conditioning. Cancel exactly.
    (if (apply = active)
      zero-interval
      (let [ambiguity (sum (map real/scale-interval states entropies))
            difference (real/add-interval (real/entropy fuel outcomes)
                                          (real/negate-interval ambiguity))]
        (select-keys difference [:lo :hi])))))

(defn- prediction [model entropies policy t n]
  (let [states (belief/rollout-state model policy n)
        outcomes (belief/predicted-outcomes model states)
        time (+ t n)]
    {:time time
     :information (display (information (:A model) entropies states outcomes))
     :negative-log-preference (cross-entropy outcomes (get-in model [:C time]))}))

(defn- identity-check [step index predictions total]
  (let [left (real/add-interval (get-in step [:risk index :engine-interval])
                                (get-in step [:ambiguity index :engine-interval]))
        right (real/add-interval (sum (map :negative-log-preference predictions))
                                 (real/negate-interval total))
        overlap? (<= (max (:lo left) (:lo right)) (min (:hi left) (:hi right)))]
    (cond-> {:risk-plus-ambiguity left
             :negative-log-preference-minus-information right
             :overlap? overlap?}
      (not overlap?) (assoc :reason :disjoint-enclosures))))

(defn- policy-display [step entropies index]
  (let [policy (get-in step [:policy index])
        current (get-in step [:belief index])
        t (:step step)]
    (if (nil? current)
      {:policy policy :status :unavailable :reason :policy-ruled-out}
      (let [model (assoc (select-keys step [:A :B :C]) :D current
                         :observations world/observation-order)
            suffix (subvec policy t)
            predictions (mapv #(prediction model entropies suffix t %)
                              (range 1 (inc (count suffix))))
            total (sum (map :information predictions))
            identity (identity-check step index predictions total)]
        {:policy policy :G (get-in step [:G index]) :remaining predictions
         :information (display total) :identity identity
         :status (if (:overlap? identity) :ok :finding)}))))

(defn- step-display [step]
  (let [entropies (mapv #(real/entropy fuel %) (:A step))]
    {:time (:step step)
     :policies (mapv #(policy-display step entropies %) (range (count (:policy step))))}))

(defn display-record
  "Read all scored observations through the stop, including an early stop's
  remaining horizon. Each policy has per-step and total bounds in nats.
  Only :display-midpoint is approximate. A disjoint identity is a finding."
  [record]
  (real/with-ln-interval-cache
    (fn []
      (let [steps (mapv step-display (take (inc (:stop record)) (:step record)))
            findings (for [{:keys [time policies]} steps
                           {:keys [policy status identity]} policies
                           :when (= :finding status)]
                       {:time time :policy policy :reason (:reason identity)})]
        {:status (if (seq findings) :finding :ok)
         :steps steps :findings (vec findings)}))))
