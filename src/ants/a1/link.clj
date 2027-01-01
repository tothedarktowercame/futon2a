(ns ants.a1.link
  "Downward predictions in the identity link from upper reports to lower conditions."
  (:require [ants.a1.model :as model]
            [ants.a1.world :as world]
            [futon2.aif.generic.belief :as belief]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.rollout-record :as rollout]
            [futon2.aif.generic.transcendental :as real]))

(defn- handoff [index value]
  (cond
    (nil? value) {:status :refused :reason :missing-handoff :index index}
    (and (vector? value) (= (count world/observation-order) (count value))
         (every? #(and (or (integer? %) (ratio? %)) (not (neg? %))) value)
         (= 1 (reduce + value)))
    value
    :else {:status :refused :reason :invalid-handoff :index index}))

(defn first-prior
  "Project the upper count-derived D through A before the first upper observation."
  [counts]
  (let [upper (generic/model-from-counts (model/input :upper counts))]
    (if (= :ok (:status upper))
      (handoff 0 (belief/predicted-outcomes upper (:D upper)))
      upper)))

(defn- compare-handoff [index expected actual]
  (let [left (handoff index expected)
        right (handoff index actual)]
    (cond
      (map? left) left
      (map? right) right
      (not= left right) {:status :refused :reason :inconsistent-handoff :index index})))

(defn next-prior
  "Read the rational handoff after an active upper turn. Use the same assembly
  as finish, including the complete posterior rather than the chosen action."
  [{:keys [model t observations record record-options phase counts-source]}]
  (let [step (when (pos-int? t) (get-in record [:step (dec t)]))]
    (if-not (and (= :active phase) step (= t (count observations)))
      {:status :refused :reason :missing-upper-turn}
      (let [options (merge {:n 256 :fuel 8} record-options)
            assembled (real/with-ln-interval-cache
                       #(rollout/assemble-step (:fuel options) model step observations options))]
        (if (:status assembled)
          assembled
          (or (when (= 1 t)
                (compare-handoff 0 (first-prior counts-source) (:handedFirst assembled)))
              (when-not (:handed-valid? assembled)
                {:status :refused :reason :invalid-handoff :index t})
              (handoff t (:handedDown assembled))))))))

(defn check-handoffs
  "Compare the priors actually handed down, in opening order, with a finished
  upper record. The terminal observation has no further downward prediction."
  [priors {:keys [stop step]}]
  (if-not (and (nat-int? stop) (vector? priors) (= (inc stop) (count priors)))
    {:status :refused :reason :missing-handoff}
    (or (some (fn [index]
                (compare-handoff index (priors index)
                                 (if (zero? index)
                                   (get-in step [0 :handedFirst])
                                   (get-in step [(dec index) :handedDown]))))
              (range (inc stop)))
        {:status :ok})))
