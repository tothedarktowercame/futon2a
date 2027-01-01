(ns ants.board.turn
  "One checked worker move. World changes are tentative until the record and trace agree."
  (:require [ants.board.model :as model]
            [ants.board.world :as world]
            [ants.v2.demo :as demo]
            [futon2.aif.generic.carry :as carry]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.transcendental :as real]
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
          (assoc finished :action action :action-index index
                 :trace observations :next-cue after)))
      (dissoc terminal :state))))

(defn- produce [input cue observe-after]
  (let [begun (trial/begin input)]
    (if (= :ok (:status begun))
      (let [step (receive begun cue)
            state (:state step)
            choice (:action state)]
        (cond
          (not= :ok (:status step)) (dissoc step :state)
          (= :selected (:status choice)) (complete state cue (:action choice) observe-after)
          (#{:indeterminate :selected-tied} (:status choice))
          (assoc (if (= :selected-tied (:status choice))
                   {:status :indeterminate :reason :tied-actions :actions (:actions choice)}
                   choice)
                 :policy-enclosures {:G (:G state)
                                     :posterior (get-in state [:posterior-enclosure :posterior])})
          :else choice))
      begun)))

(defn- check-proposal [result]
  (if (:record result)
    (verify result (:trace result))
    result))

(defn checked-trial
  "Score a hard cue and ask observe-after for the cue after the proposed action.
  The callback must be pure. It receives only the selected action keyword."
  [counts cue observe-after]
  (check-proposal
   (real/with-ln-interval-cache #(produce (model/input counts) cue observe-after))))

(defn- publish
  "Check the sensed cue and the actual destination before publishing a move."
  [world ant result sensed]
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
            actual (trace sensed action-index after)
            checked (verify result actual)]
        (cond
          (not= :ok (:status checked)) (assoc checked :world world)
          (not= actual (:trace result)) {:status :refused :reason :trace-mismatch :world world}
          :else (assoc checked :ant ant :world candidate :event event :next-cue after))))))

(defn apply-move
  "Recheck a standalone move against this worker's current cues."
  [world ant result]
  (publish world ant result (world/sense world ant)))

(defn- propose [world ant input]
  (produce input (world/sense world ant)
           (fn [action] (world/sense (first (world/act world ant action)) ant))))

(defn prepare-move
  "Produce a fresh proposal inside this worker's logarithm scope."
  [world ant counts]
  (real/with-ln-interval-cache #(propose world ant (model/input counts))))

(defn- propose-successor [world ant previous prepared]
  (let [{:keys [status input] :as successor} (model/successor previous)]
    (cond
      (not= :ok status) successor
      (not= ant (:ant previous))
      {:status :refused :reason :worker-mismatch}
      (and (some? prepared) (not= (:counts input) (:counts prepared)))
      {:status :refused :reason :carry-count-mismatch}
      (and (some? prepared) (not= (:novelty input) (:novelty prepared)))
      {:status :refused :reason :carry-novelty-mismatch}
      (and (some? prepared) (not= input prepared))
      {:status :refused :reason :carry-input-mismatch}
      :else (propose world ant input))))

(defn prepare-advance
  "Prepare the successor and produce its trial in a single worker scope."
  [world ant previous prepared]
  (real/with-ln-interval-cache #(propose-successor world ant previous prepared)))

(defn commit-proposal
  "Check a proposal against the original sensing world and enact it on the current world."
  [snapshot world ant previous proposal]
  (let [sensed (world/sense snapshot ant)
        current (world/sense world ant)
        old (get-in previous [:record :step 1 :obs])
        result (cond-> (check-proposal proposal)
                 (and (some? old) (not= old sensed))
                 (assoc :cue-change {:old old :new sensed})
                 (not= sensed current)
                 (assoc :cue-change {:old sensed :new current}))]
    (cond
      (not= :ok (:status result)) (assoc result :world world)
      (nil? (:record previous)) (publish world ant result sensed)
      :else
      (let [chain (carry/check-chain-rounded model/grid-exponent
                                             (mapv carry/chain-entry [previous result]))]
        (if (= :ok (:status chain))
          (publish world ant (assoc result :chain chain) sensed)
          (assoc chain :world world))))))

(defn move
  "Run one worker's checked trial without advancing the round or another worker."
  [world ant counts]
  (commit-proposal world world ant nil (prepare-move world ant counts)))

(defn advance
  "Continue the same worker's checked move without ticking the world.
  A changed cue is a new observation, not a break in count continuity.
  If a prepared input is supplied, require it to match the stopped trial's successor."
  ([world ant previous]
   (advance world ant previous nil))
  ([world ant previous prepared]
   (commit-proposal world world ant previous (prepare-advance world ant previous prepared))))
