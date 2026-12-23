(ns ants.v2.demo
  "Run the prepared one-ant trial through the generic A0 engine only."
  (:require [ants.v2.world :as world]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [futon2.aif.generic.model :as model]
            [futon2.aif.generic.trial :as trial]))

(def default-seed 42)
(def schema-id :ants.v2/a0-trial-v1)
(def ^:private turn-fuel 8)

(defn- horizon? [h]
  (and (integer? h) (<= 1 h 4)))

(defn bundled-model
  "Read the prepared model; optional H selects a declared habit-count row."
  [h]
  (let [input (edn/read-string (slurp (io/resource "ants/v2/model.edn")))
        h (or h (:horizon input))
        prepared (dissoc input :alternate-habit-counts)]
    (if (= h (:horizon input))
      prepared
      (-> prepared
          (assoc :horizon h)
          (assoc-in [:counts :e] (get-in input [:alternate-habit-counts h]))))))

(defn check-completion
  "Require both engine verdicts and a one-for-one match of trace to record.
  This checks retained identities, not external-world causal provenance."
  [h {:keys [record verdict]} trace]
  (cond
    (not= :valid (:run verdict))
    {:status :refused :reason :invalid-run-verdict}

    (not= :valid (get-in verdict [:counts :QCountsValid]))
    {:status :refused :reason :invalid-counts-verdict}

    (not (and (= h (:stop record))
              (= (inc h) (count trace) (count (:step record)) (count (:rcv record)))
              (= (vec (range (inc h))) (mapv :t trace))))
    {:status :refused :reason :trace-shape-mismatch}

    (not= (:rcv record) (mapv #(model/received :said (:observation %)) trace))
    {:status :refused :reason :trace-observation-mismatch}

    (not (and (nil? (:enacted-index (peek trace)))
              (= (mapv :action (:step record)) (mapv :enacted-index trace))))
    {:status :refused :reason :trace-action-mismatch}

    :else {:status :ok}))

(defn- engine-outcome [stage outcome]
  ;; Preserve typed refusal details, not the entire in-progress engine state.
  (assoc (dissoc outcome :state :masses) :stage stage))

(defn- selected-index [choice]
  (case (:status choice)
    :selected (:action choice)
    :selected-tied (first (:actions choice))
    nil))

(defn- trace-row [t observation choice]
  {:t t :observation observation
   :engine-choice (some-> choice (dissoc :masses))
   :enacted-index nil :effect nil})

(defn- response [base trace outcome]
  (merge base
         {:trace trace :delivered? (boolean (some #(= :delivered-food (:effect %)) trace))}
         outcome))

(defn- notify-step! [on-step started t observation choice index effect environment state]
  (when on-step
    (on-step {:t t :observation observation :choice choice :enacted-index index
              :effect effect :world-after environment :state state
              :elapsed-ms (quot (- (System/nanoTime) started) 1000000)})))

(defn- run-started [seed actions horizon begun {:keys [on-start on-step]}]
  (let [base {:schema/id schema-id :seed seed :horizon horizon}
        initial (world/start seed)]
    (when on-start (on-start initial))
    (loop [state begun environment initial trace [] t 0]
      (let [started (when on-step (System/nanoTime))
            observation (world/observe environment)
            step (trial/step turn-fuel state (model/received :said observation))
            next-state (:state step)
            phase (:phase next-state)
            ;; Do not reuse an earlier action carried in a failed state.
            choice (when (= :ok (:status step)) (:action next-state))
            row (trace-row t observation choice)
            recorded (conj trace row)
            u (selected-index choice)]
        (cond
          (not= :ok (:status step))
          (response base recorded (engine-outcome :step step))

          (or (and (< t horizon) (not= :active phase))
              (and (= t horizon) (not= :stopped-at-horizon phase)))
          (response base recorded {:status :refused :stage :step :reason :unexpected-phase
                                   :phase phase})

          (#{:indeterminate :refused} (:status choice))
          (response base recorded (engine-outcome :action choice))

          (= t horizon)
          (if (and (= :none (:status choice)) (= :last-step (:reason choice)))
            (let [_ (notify-step! on-step started t observation choice nil nil environment next-state)
                  finished (trial/finish next-state)]
              (response base recorded
                        (if (:status finished)
                          (engine-outcome :finish finished)
                          (merge (select-keys finished [:record :verdict])
                                 (check-completion horizon finished recorded)))))
            (response base recorded {:status :refused :stage :action
                                     :reason :expected-terminal-no-action}))

          (and (integer? u) (<= 0 u) (< u (count actions)))
          (let [{:keys [world effect]} (world/enact environment (get actions u))]
            (notify-step! on-step started t observation choice u effect world next-state)
            (recur next-state world
                   (conj trace (assoc row :enacted-index u :effect effect)) (inc t)))

          :else
          (response base recorded {:status :refused :stage :action
                                   :reason :no-certified-index}))))))

(defn- delta-beta-for
  "Derive exact δβ = β_prior · 2^-12 from a positive integer or ratio;
  return nil for an invalid prior. See futon2/holes/labs/wm-contract/LOCK-A0-A3.md:1044."
  [beta-prior]
  (when (and (or (integer? beta-prior) (ratio? beta-prior)) (pos? beta-prior))
    (/ beta-prior 4096)))

(defn run-trial
  "Run a counts-mode input compatible with the demo world. Validate the
  model before initializing or observing the world. A supplied :delta-beta
  must match the derived value. No early stop is declared. Optional observers
  see the initial world and successful steps (after enactment, if any)."
  ([seed input] (run-trial seed input nil))
  ([seed {:keys [horizon actions observations beta-prior delta-beta] :as input} observers]
   (let [base {:schema/id schema-id :seed seed :horizon horizon}
         derived (delta-beta-for beta-prior)
         rejected (cond
                    (not (int? seed)) :invalid-seed
                    (not (horizon? horizon)) :invalid-horizon
                    (not (contains? input :counts)) :counts-required
                    (some? (:stop-test input)) :external-stop-test-unsupported
                    (not= actions world/action-order) :incompatible-actions
                    (not= observations world/observation-order) :incompatible-observations
                    (nil? derived) :invalid-beta-prior
                    (and (contains? input :delta-beta) (not= derived delta-beta)) :delta-beta-mismatch)]
     (if rejected
       (response base [] {:status :refused :stage :begin :reason rejected})
       (let [begun (trial/begin (assoc input :delta-beta derived))]
         (if (= :ok (:status begun))
           (run-started seed actions horizon begun observers)
           (response base [] (engine-outcome :begin begun))))))))

(defn run-demo
  ([seed horizon] (run-demo seed horizon nil))
  ([seed horizon observers]
   (run-trial seed (bundled-model horizon) observers)))
