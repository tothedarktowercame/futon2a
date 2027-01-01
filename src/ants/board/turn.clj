(ns ants.board.turn
  "One checked worker move. World changes are tentative until the record and trace agree."
  (:require [ants.board.model :as model]
            [ants.board.world :as world]
            [ants.v2.demo :as demo]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.trial :as trial]))

(def ^:private fuel 8)

(defn- receive [state cue]
  (trial/step fuel state (generic/received :said cue)))

(defn- trace [cue index after]
  [{:t 0 :observation cue :enacted-index index}
   {:t 1 :observation after :enacted-index nil}])

(defn- verify [result trace]
  (let [verdict (trial/check-record (:record result))
        completion (demo/check-completion 1 (assoc result :verdict verdict) trace)]
    (cond
      (not= :ok (:status completion)) completion
      ;; The numerical tolerance can admit an edited count. Also require the
      ;; exact record retained by the stopped trial, as for successor-input.
      (not= (:record result) (get-in result [:state :record]))
      {:status :refused :reason :record-changed}
      (not= :ok (:status (demo/check-completion 1 result trace)))
      {:status :refused :reason :invalid-stored-verdict}
      :else (assoc result :verdict verdict :completion completion :status :ok))))

(defn- complete [state cue index observe-after]
  (let [action (world/action-order index)
        after (observe-after action)
        terminal (receive state after)]
    (if (= :ok (:status terminal))
      (let [finished (trial/finish (:state terminal))
            observations (trace cue index after)]
        (if (:status finished)
          (dissoc finished :state)
          (verify (assoc finished :action action :action-index index
                         :trace observations :next-cue after)
                  observations)))
      (dissoc terminal :state))))

(defn checked-trial
  "Score a hard cue and ask observe-after for the cue after the proposed action.
  The callback must be pure. It receives only the selected action keyword."
  [counts cue observe-after]
  (let [begun (trial/begin (model/input counts))]
    (if (= :ok (:status begun))
      (let [step (receive begun cue)
            choice (get-in step [:state :action])]
        (cond
          (not= :ok (:status step)) (dissoc step :state)
          (= :selected (:status choice)) (complete (:state step) cue (:action choice) observe-after)
          (= :selected-tied (:status choice)) {:status :indeterminate :reason :tied-actions
                                              :actions (:actions choice)}
          :else choice))
      begun)))

(defn apply-move
  "Recheck the proposed move against this worker's current cues and publish only a valid world."
  [world ant result]
  (let [{:keys [status action action-index]} result]
    (cond
      (not= :ok status) (assoc result :world world)
      (not= :ok (get-in result [:completion :status]))
      {:status :refused :reason :invalid-stored-completion :world world}
      (not (and (int? action-index) (some? action) (= action (get world/action-order action-index))))
      {:status :refused :reason :invalid-action :world world}
      :else
      (let [[candidate event] (world/act world ant action)
            after (world/sense candidate ant)
            actual (trace (world/sense world ant) action-index after)
            checked (verify result actual)]
        (cond
          (not= :ok (:status checked)) (assoc checked :world world)
          (not= actual (:trace result)) {:status :refused :reason :trace-mismatch :world world}
          :else (assoc checked :world candidate :event event :next-cue after))))))

(defn move
  "Run one worker's checked trial without advancing the round or another worker."
  [world ant counts]
  (let [observe-after (fn [action] (world/sense (first (world/act world ant action)) ant))
        result (checked-trial counts (world/sense world ant) observe-after)]
    (apply-move world ant result)))
