(ns ants.a1.link
  "The identity link between upper reports and lower opening conditions."
  (:require [ants.a1.model :as model]
            [ants.a1.world :as world]
            [futon2.aif.generic.belief :as belief]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.rollout-record :as rollout]
            [futon2.aif.generic.transcendental :as real]
            [futon2.aif.generic.trial :as trial]))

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
  [config counts]
  (let [upper (generic/model-from-counts (model/input config :upper counts))]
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
  [config {:keys [model t observations record record-options phase counts-source]}]
  (let [step (when (pos-int? t) (get-in record [:step (dec t)]))]
    (if-not (and (= :active phase) step (= t (count observations)))
      {:status :refused :reason :missing-upper-turn}
      (let [options (merge {:n 256 :fuel 8} record-options)
            assembled (real/with-ln-interval-cache
                       #(rollout/assemble-step (:fuel options) model step observations options))]
        (if (:status assembled)
          assembled
          (or (when (= 1 t)
                (compare-handoff 0 (first-prior config counts-source) (:handedFirst assembled)))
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

(def ^:private fuel 8)

(defn- likelihood [row xi]
  ;; A point must read its column exactly. For mixtures use the exact
  ;; midpoint of the engine's outward-rounded exp interval, with fuel 8.
  (let [active (filter #(pos? (second %)) (map vector row xi))]
    (cond
      (some #(zero? (first %)) active) 0
      (= 1 (count active)) (ffirst active)
      :else
      (let [weighted (reduce (fn [total [p weight]]
                               (let [log (real/ln-interval fuel p)]
                                 (if (:status log)
                                   (reduced log)
                                   (real/add-interval total (real/scale-interval weight log)))))
                             {:lo 0 :hi 0} active)
            interval (if (:status weighted) weighted (real/exp-of-interval fuel weighted))]
        (if (:status interval)
          interval
          (/ (+ (:lo interval) (:hi interval)) 2))))))

(defn check-upward
  "Check both uses of the lower opening estimate, including the learning vector."
  [lower-record receipt]
  (let [x (get-in lower-record [:smoothed 0])]
    (cond
      (nil? x) {:status :refused :reason :missing-estimate}
      (not= :soft (:kind receipt)) {:status :refused :reason :missing-soft-receipt}
      (not= x (:xi receipt)) {:status :refused :reason :xi-mismatch}
      (not= x (:l receipt)) {:status :refused :reason :learning-vector-mismatch}
      :else {:status :ok})))

(defn soft-receipt
  "Read X from a checked lower run. Use the upper likelihood as the identity
  link's kernel and the same X for perception and learning."
  [upper {:keys [status record estimate verdict]}]
  (let [x (get-in record [:smoothed 0])
        kernel (get-in upper [:model :A])]
    (cond
      (not (and (= :ok status) (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid]))))
      {:status :refused :reason :unchecked-lower-run}
      (not= estimate x) {:status :refused :reason :estimate-mismatch}
      (map? (handoff 0 x)) {:status :refused :reason :invalid-estimate}
      :else
      (let [values (real/with-ln-interval-cache #(mapv (fn [row] (likelihood row x)) kernel))
            numbers {:K kernel :xi x :l x :likelihood values}]
        (if-let [failure (some #(when (map? %) %) values)]
          (assoc failure :numbers numbers)
          (generic/received :soft numbers))))))

(defn step-up
  "Feed one lower estimate into the upper trial. No action is enacted."
  [upper lower]
  (let [receipt (soft-receipt upper lower)]
    (if (:status receipt) receipt (trial/step fuel upper receipt))))

(defn finish-upper
  "Finish the upper trial and require both verdicts. The engine certifies
  soft likelihoods at assembly, when the run tolerance is known."
  [upper]
  (let [{:keys [record] :as finished} (trial/finish upper)
        verdict (when record (trial/check-record record))]
    (cond
      (:status finished) (assoc finished :receipts (:observations upper))
      (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid]))
      (assoc finished :status :ok :verdict verdict)
      :else
      {:status :refused :reason (or (:reason verdict) (get-in verdict [:errors 0 :part])
                                    :invalid-counts-verdict)
       :verdict verdict :receipts (:rcv record) :delta (:delta record) :n (:n record)})))
