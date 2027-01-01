(ns ants.a1.carry
  "Check one seam and prepare rounded counts from the actual stopped trial.
  Each level keeps its own predecessor. The model regenerates W at the next
  opening, where the lower trial also receives its new handed prior."
  (:require [ants.a1.model :as model]
            [futon2.aif.generic.carry :as carry]))

(defn- successor [finished]
  (let [state (:state finished)
        settings (assoc (select-keys (:model state) [:states :observations :actions
                                                    :horizon :policy-order])
                        :epoch nil :rates (:rates-source state) :stop-test (:stop-test state)
                        :carry {:mode :rounded :grid-exponent model/grid-exponent})]
    (carry/successor-input finished settings)))

(defn advance
  "Check the actual incoming seam before releasing the next a, c, d and e.
  A first trial has no incoming seam. Retain the engine's raw record intact."
  [previous finished]
  (let [chain (when previous
                (carry/check-chain-rounded model/grid-exponent
                                           (mapv carry/chain-entry [previous finished])))]
    (if (and chain (not= :ok (:status chain)))
      (assoc chain :reason (or (:reason chain) (:kind chain)))
      (let [next (successor finished)]
        (if (= :ok (:status next))
          {:status :ok :chain chain :counts (get-in next [:input :counts])}
          next)))))
