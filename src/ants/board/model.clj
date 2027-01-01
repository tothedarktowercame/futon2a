(ns ants.board.model
  "The counted, one-move model for a single worker's local conditions."
  (:require [ants.board.world :as world]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [futon2.aif.generic.carry :as carry]))

(def ^:private template
  (let [{:keys [successors] :as data} (edn/read-string (slurp (io/resource "ants/board/model.edn")))
        zeros (vec (repeat (count world/observation-order) 0))]
    (-> data
        (dissoc :successors)
        (assoc :states world/observation-order
               :observations world/observation-order
               :actions world/action-order
               :B (mapv (fn [action] (mapv #(assoc zeros % 1) action)) successors)))))

(def initial-counts (:counts template))

(defn novelty-weights
  "Transpose the state-first counts into W[cue,state] using Concentrations.trial_novelty."
  [a]
  (apply mapv vector
         (mapv (fn [row]
                 (let [total (reduce + row)]
                   (mapv #(/ (- (/ 1 %) (/ 1 total)) 2) row)))
               a)))

(defn input
  "Use the worker's counts, rebuilding novelty for this trial."
  [counts]
  (assoc template :counts counts :novelty (novelty-weights (:a counts))))

(def grid-exponent 8)

(defn successor
  "Build the next counted input from the stopped trial, including fresh W on its carry grid."
  [previous]
  (let [state (:state previous)
        settings (assoc (select-keys (:model state) [:states :observations :actions
                                                    :horizon :policy-order])
                        :epoch nil :rates (:rates-source state) :stop-test (:stop-test state)
                        :carry {:mode :rounded :grid-exponent grid-exponent})
        result (carry/successor-input previous settings)]
    (if (= :ok (:status result))
      ;; The generic successor retains the previous W. The board's W is a
      ;; function of the new, rounded counts, not a separately learned table.
      (assoc-in result [:input :novelty] (novelty-weights (get-in result [:input :counts :a])))
      result)))
