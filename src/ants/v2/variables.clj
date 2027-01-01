(ns ants.v2.variables
  "One counted episode with an explicit novelty table and unequal habits."
  (:require [ants.v2.demo :as demo]
            [ants.v2.world :as world]
            [futon2.aif.generic.trial :as trial]))

(defn novelty-weights
  "The ant gives a rare state/cue pair more credit. Transpose the reciprocal
  counts from A's state-first order into W's observation-first order."
  [counts]
  (apply mapv vector (mapv (fn [row] (mapv #(/ 1 %) row)) counts)))

(defn episode-model []
  (let [model (-> (demo/bundled-model 2)
                  (assoc-in [:counts :a 1 1] 9)
                  (assoc-in [:counts :a 3 3] 25)
                  (assoc-in [:counts :e] [1 3 1 1]))]
    (assoc model :novelty (novelty-weights (get-in model [:counts :a])))))

(defn episode
  ([] (episode demo/default-seed))
  ([seed]
   (let [states (atom [])
         result (demo/run-trial seed (episode-model)
                                {:on-start #(swap! states conj %)
                                 :on-step (fn [{:keys [enacted-index world-after]}]
                                            (when (some? enacted-index)
                                              (swap! states conj world-after)))})]
     (when-not (= :ok (:status result))
       (throw (ex-info "Ant episode did not complete" (select-keys result [:stage :reason]))))
     (assoc result :worlds @states))))

(defn- row [id file line engine step value exercised? note]
  {:id id :file file :line line :engine engine :step step
   :example-value value :exercised? (boolean exercised?) :note note})

(defn- distinct-values? [xs] (< 1 (count (distinct xs))))

(defn rows
  "Read the checked record. Policy 1 is [forage return] in engine order."
  [{:keys [record worlds trace]}]
  (let [[start next] (:step record)
        p 1
        term (fn [step k] (get-in step [k p :value]))
        varies? (fn [step k] (distinct-values? (map :value (k step))))
        model "resources/ants/v2/model.edn"
        demo "src/ants/v2/demo.clj"
        world "src/ants/v2/world.clj"
        here "src/ants/v2/variables.clj"
        counts (:wholeCounts record)
        before [(:aBefore counts) (:cBefore counts) (:dBefore record) (:eBefore record)]
        after [(:aAfter counts) (:cAfter counts) (:dAfter record) (:eAfter record)]]
    [(row :o world 14 'model/received 1 (world/observation-order (:obs next))
          (distinct-values? (map :obs (:step record))) "Sensor cue")
     (row :s world 23 'model/model-from-counts 1
          (select-keys (worlds 1) [:tile :cargo? :delivered?])
          (distinct-values? (map :tile worlds)) "Hidden world after pickup")
     (row :belief demo 86 'belief/belief-under 1 (get-in next [:belief p 2])
          (distinct-values? (:belief next)) "Carrying probability under forage then return")
     (row :A here 15 'model/model-from-counts 0 (get-in start [:A 1])
          (distinct-values? (get-in start [:A 1])) "Cue probabilities at the food tile")
     (row :B model 8 'belief/predicted-state 1 (mapv #(get-in % [0 2]) (:B start))
          (distinct-values? (:B start)) "Chance of carrying from home by action")
     (row :C model 11 'model/preference-at 0 (first (:C start))
          (distinct-values? (first (:C start))) "Preferred cues in sensor order")
     (row :D model 12 'model/model-from-counts 0 (:D start)
          (distinct-values? (:D start)) "Initial state probabilities")
     (row :E here 17 'trial/recorded-habits 0 (mapv :value (:E start))
          (varies? start :E) "Habit weights in policy order")
     (row :F demo 86 'free-energy/free-energy 1 (double (term next :F))
          (varies? next :F) "Free energy of the observed prefix for policy 1")
     (row :G demo 86 'efe/expected-free-energies 0 (double (get-in start [:G p]))
          (distinct-values? (:G start)) "Expected free energy for policy 1")
     (row :risk demo 86 'efe/step-risk 0 (double (term start :risk))
          (varies? start :risk) "Policy 1 mismatch with preferred cues over the horizon")
     (row :ambiguity here 15 'efe/step-ambiguity 0 (double (term start :ambiguity))
          (varies? start :ambiguity) "Policy 1 expected cue uncertainty over the horizon")
     (row :novelty here 18 'efe/novelty-from 0 (double (term start :novelty))
          (and (pos? (term start :novelty)) (varies? start :novelty))
          "Policy 1 credit for less familiar state and cue pairs")
     (row :policy-posterior demo 86 'rollout-record/attach-posterior 1
          (mapv double (:posterior next)) (distinct-values? (:posterior next))
          "Policy probabilities in order FF FR RF RR")
     (row :action demo 119 'action/select-action 1 (world/action-order (:action next))
          (= (:action next) (:enacted-index (trace 1))) "Second action delivers food")
     (row :precision demo 86 'precision/settle-precision 1
          {:beta (:beta next) :gamma (/ 1 (:beta next))
           :bracket (get-in next [:precision :beta-bracket])}
          (not= (:beta0 next) (:beta next)) "Settled inverse temperature and its reciprocal")
     (row :learning-counts demo 109 'run-record/learned-counts :finish
          {:E1 [(get (:eBefore record) p) (double (get (:eAfter record) p))]}
          (every? true? (map not= before after)) "A C D E all changed. Policy 1 habit before and after")]))

(defn print-episode! []
  (let [result (episode)]
    (doseq [entry (rows result)] (prn entry))
    (let [verdict (trial/check-record (:record result))]
      (prn {:run (:run verdict) :QCountsValid (get-in verdict [:counts :QCountsValid])}))))
