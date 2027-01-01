(ns ants.a1.model
  "Counted inputs for Alice's upper and lower trials."
  (:require [ants.a1.world :as world]
            [ants.board.model :as board]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

(defn default-configuration
  "Read the shipped model once at the boundary of a new run."
  []
  (edn/read-string (slurp (io/resource "ants/a1/model.edn"))))

(def ^:private actions
  {:upper world/upper-actions :lower world/lower-actions})

(defn initial-counts [config]
  (into {} (for [level (keys actions)]
             [level (merge (get-in config [:common :counts])
                           (get-in config [level :counts]))])))

(defn input
  "Build a counted input for one level, regenerating W from its current a."
  ([config level] (input config level (get (initial-counts config) level)))
  ([config level counts]
   (when-not (contains? actions level)
     (throw (ex-info "Unknown ant model level" {:level level})))
   (assoc (merge (:common config) (get config level))
          :carry (get-in config [:common :carry])
          :rates (merge (get-in config [:common :rates]) (get-in config [level :rates]))
          :states world/observation-order
          :observations world/observation-order
          :actions (get actions level)
          :counts counts
          :novelty (board/novelty-weights (:a counts)))))
