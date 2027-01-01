(ns ants.a1.lower
  "One stopped trial of Alice's local actions, with a checked observation prefix."
  (:require [ants.a1.model :as model]
            [ants.a1.world :as world]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.transcendental :as real]
            [futon2.aif.generic.trial :as trial]))

(def ^:private fuel 8)

(defn- produce [world input reading]
  (loop [state (trial/begin input)
         world world
         index reading
         cues []
         events []]
    (if (not= :ok (:status state))
      state
      (let [cue (world/sense world index)
            step (trial/step fuel state (generic/received :said cue))
            next-state (:state step)
            choice (:action next-state)
            cues (conj cues cue)
            next-index (inc index)]
        (cond
          (not= :ok (:status step)) (dissoc step :state)
          ;; The stopping reading can have a pending choice. Never enact it.
          (some? (:stop next-state))
          (let [finished (trial/finish next-state)]
            (if (:status finished)
              (dissoc finished :state)
              (assoc finished :world world :events events :cues cues :stop-reason (:phase next-state)
                     :next-reading next-index :actions-taken (count events))))
          (= :selected (:status choice))
          (let [[after event] (world/act world (world/lower-actions (:action choice)))]
            (recur next-state after next-index cues (conj events event)))
          (= :selected-tied (:status choice))
          {:status :indeterminate :reason :tied-actions :actions (:actions choice)}
          :else choice)))))

(defn- checked-result [{:keys [record state events cues] :as result}]
  (let [verdict (trial/check-record record)
        stop (:stop record)
        estimate (get-in record [:smoothed 0])
        error (cond
                (not= :valid (:run verdict)) :invalid-run-verdict
                (not= :valid (get-in verdict [:counts :QCountsValid])) :invalid-counts-verdict
                (not= record (:record state)) :record-changed
                (not= stop (count events) (dec (count cues))) :prefix-length-mismatch
                (not= (mapv #(generic/received :said %) cues) (vec (take (inc stop) (:rcv record))))
                :trace-observation-mismatch
                (not= (mapv #(get world/lower-actions (:action %)) (take stop (:step record)))
                      (mapv :action events)) :trace-action-mismatch
                (not= (- 1 (reduce max estimate)) (get-in record [:testValue stop]))
                :stop-estimate-mismatch)]
    (if error
      {:status :refused :reason error :verdict verdict}
      (assoc result :status :ok :verdict verdict :stop stop :estimate estimate
             :counts {:a (get-in record [:wholeCounts :aAfter])
                      :c (get-in record [:wholeCounts :cAfter])
                      :d (:dAfter record) :e (:eAfter record)}))))

(defn run
  "Run one local trial from reading index READING. A nil prior uses the counts.
  Publish the new world and learned counts only after checking the stopped prefix."
  ([config world counts reading] (run config world counts nil reading))
  ([config world counts handed-D reading]
   (let [input (cond-> (model/input config :lower counts) (some? handed-D) (assoc :handed-D handed-D))
         result (real/with-ln-interval-cache #(produce world input reading))
         checked (if (:record result) (checked-result result) result)]
     (if (= :ok (:status checked)) checked (assoc checked :world world)))))
