(ns ants.a1.check
  "Audit a two-level round from its records and the world at its opening."
  (:require [ants.a1.model :as model]
            [ants.a1.world :as world]
            [futon2.aif.generic.belief :as belief]
            [futon2.aif.generic.carry :as carry]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.trial :as trial]))

(defn- failure [reason & details]
  (assoc (apply hash-map details) :status :failed :reason reason))

(defn- part [check]
  (try
    (or (check) {:status :passed})
    (catch RuntimeException _ (failure :malformed-data))
    (catch AssertionError _ (failure :invalid-engine-input))))

(defn- opening-counts [record]
  {:a (get-in record [:wholeCounts :aBefore]) :c (get-in record [:wholeCounts :cBefore])
   :d (:dBefore record) :e (:eBefore record)})

(defn- record-error [level turn record]
  (let [verdict (trial/check-record record)
        expected (generic/model-from-counts (model/input level (opening-counts record)))
        steps (take (inc (:stop record)) (:step record))]
    (cond
      (not= :valid (:run verdict) (get-in verdict [:counts :QCountsValid]))
      (failure :invalid-record :level level :turn turn :verdict verdict)
      (not= :ok (:status expected))
      (failure :invalid-model :level level :turn turn)
      (not-every? #(and (= (:A expected) (:A %)) (= (:B expected) (:B %))
                        (= (:novelty expected) (:W %)) (= (:policy-order expected) (:policy %))
                        (= (:C expected) (:C %))) steps)
      (failure :model-mismatch :level level :turn turn))))

(defn- records-error [{:keys [upper lower]}]
  (or (record-error :upper 0 upper)
      (some identity (map-indexed #(record-error :lower %1 %2) lower))))

(defn- prediction [upper {:keys [step policy belief posterior]}]
  (let [states (mapv (fn [path mass]
                       (belief/q-predicted-state (get-in upper [:B (path step)]) mass))
                     policy belief)]
    (mapv #(belief/weighted-sum posterior %) (apply mapv vector states))))

(defn- down-error [start {:keys [priors records]}]
  (let [upper (generic/model-from-counts (model/input :upper (get-in start [:counts :upper])))
        steps (get-in records [:upper :step])
        lower (:lower records)
        first-law (when (= :ok (:status upper)) (belief/predicted-outcomes upper (:D upper)))]
    (cond
      (not= :ok (:status upper)) (failure :invalid-upper-model)
      (not= (count priors) (count lower) (count steps)) (failure :prior-count)
      (not= first-law (:handedFirst (first steps))) (failure :opening-prediction :turn 0)
      :else
      (some (fn [turn]
              (let [step (when (pos? turn) (nth steps (dec turn)))
                    state (when step (prediction upper step))
                    law (if step (belief/predicted-outcomes upper state) first-law)]
                (cond
                  (and step (not= state (:predictedNext step)))
                  (failure :state-prediction :turn turn)
                  (and step (not= law (:handedDown step)))
                  (failure :outcome-prediction :turn turn)
                  (not= law (nth priors turn) (:dHanded (nth lower turn)))
                  (failure :handed-prior :turn turn))))
            (range (count lower))))))

(defn- up-error [{:keys [receipts records]}]
  (let [lower (:lower records)
        upper (:upper records)]
    (if (not= (count receipts) (count lower) (count (:rcv upper)))
      (failure :receipt-count)
      (some (fn [turn]
              (let [receipt (nth receipts turn)
                    estimate (get-in lower [turn :smoothed 0])]
                (cond
                  (not= :soft (:kind receipt)) (failure :receipt-kind :turn turn)
                  (not= estimate (:xi receipt)) (failure :xi-mismatch :turn turn)
                  (not= estimate (:l receipt)) (failure :learning-vector-mismatch :turn turn)
                  (not= (:K receipt) (get-in upper [:step turn :A]))
                  (failure :kernel-mismatch :turn turn)
                  (not= receipt (get-in upper [:rcv turn])) (failure :receipt-mismatch :turn turn))))
            (range (count lower))))))

(defn- prefix? [record horizon actions]
  (let [{:keys [stop step rcv]} record]
    (and (nat-int? stop) (<= stop horizon)
         (= (inc horizon) (count step) (count rcv))
         (every? some? (take (inc stop) rcv))
         (every? nil? (drop (inc stop) rcv))
         (every? #(contains? actions (:action %)) (take stop step))
         (every? #(nil? (:action %)) (drop stop step)))))

(defn- readings [{:keys [upper lower]}]
  ;; A terminal local cue can lead to an upper action, never a local action.
  (for [[turn local] (map-indexed vector lower)
        index (range (inc (:stop local)))]
    (let [action (cond
                   (< index (:stop local))
                   [:lower turn index (world/lower-actions (get-in local [:step index :action]))]
                   (< turn (:stop upper))
                   [:upper turn turn (world/upper-actions (get-in upper [:step turn :action]))])]
      {:turn turn :step index :cue (get-in local [:rcv index]) :action action})))

(defn- prefix-error [start {:keys [records events next-reading]}]
  (let [{:keys [upper lower]} records
        horizon (:horizon (model/input :upper))]
    (cond
      (not= horizon (:stop upper)) (failure :upper-stop)
      (not= (inc horizon) (count lower)) (failure :lower-run-count)
      (not (prefix? upper horizon world/upper-actions)) (failure :upper-prefix)
      (not-every? #(prefix? % (:horizon (model/input :lower)) world/lower-actions) lower)
      (failure :lower-prefix)
      (not= next-reading (+ (:next-reading start) (reduce + (map #(inc (:stop %)) lower))))
      (failure :reading-count)
      (not= (keep :action (readings records)) (mapv (juxt :level :turn :step :action) events))
      (failure :action-prefix))))

(defn- replay-error [start {:keys [records events world]}]
  (loop [current (:world start), reading (:next-reading start), cues (readings records), events events]
    (if-let [{:keys [turn step cue action]} (first cues)]
      (cond
        (not= (generic/received :said (world/sense current reading)) cue)
        (failure :cue-mismatch :turn turn :step step :reading reading)
        (nil? action) (recur current (inc reading) (rest cues) events)
        :else
        (let [[after event] (world/act current (last action))]
          (if (= event (dissoc (first events) :level :turn :step))
            (recur after (inc reading) (rest cues) (rest events))
            (failure :event-mismatch :turn turn :step step))))
      (cond
        (seq events) (failure :extra-event)
        (not= current world) (failure :final-world)))))

(defn- rounded [value]
  (let [scale (bit-shift-left 1 model/grid-exponent)
        scaled (* scale value)]
    (if (integer? scaled) value (/ (inc (quot scaled 1)) scale))))

(defn- outgoing [record]
  (let [whole (:wholeCounts record)]
    {:a (mapv #(mapv rounded %) (:aAfter whole)) :c (mapv rounded (:cAfter whole))
     :d (mapv rounded (:dAfter record)) :e (mapv rounded (:eAfter record))}))

(defn- chain-error [start result level records]
  (let [input (model/input level)
        adapter (assoc (select-keys input [:states :observations :actions :carry/b :stop-test])
                       :stop-test (:stop-test input)
                       :policy-order (generic/enumerate-policies (:actions input) (:horizon input)))
        prior (get-in start [:records level])
        previous (if (= level :lower) (last prior) prior)
        chain (cond->> records previous (cons previous))
        checked (carry/check-chain-rounded model/grid-exponent
                                           (mapv #(hash-map :record % :adapter adapter) chain))]
    (cond
      (not= :ok (:status checked)) (failure :invalid-seam :level level :detail checked)
      (not= (get-in start [:counts level]) (opening-counts (first records)))
      (failure :opening-counts :level level)
      (not= (outgoing (last records)) (get-in result [:counts level]))
      (failure :outgoing-counts :level level))))

(defn check-round
  "Check a round using START with :world, :counts and :next-reading.
  Pass the previous round as START to include both incoming cross-round seams.
  The audit ignores stored verdicts, timings and stopped trial objects."
  [start result]
  (let [records (:records result)
        parts {:records (part #(records-error records))
               :down (part #(down-error start result))
               :up (part #(up-error result))
               :prefixes (part #(prefix-error start result))
               :world (part #(replay-error start result))
               :chains (part #(or (chain-error start result :lower (:lower records))
                                  (chain-error start result :upper [(:upper records)])))}]
    {:status (if (every? #(= :passed (:status %)) (vals parts)) :valid :invalid)
     :parts parts}))
