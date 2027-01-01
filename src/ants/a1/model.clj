(ns ants.a1.model
  "Counted inputs for Alice's upper and lower trials."
  (:require [ants.a1.world :as world]
            [ants.board.model :as board]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

(def ^:private data
  (edn/read-string (slurp (io/resource "ants/a1/model.edn"))))

(def ^:private actions
  {:upper world/upper-actions :lower world/lower-actions})

(def grid-exponent (get-in data [:common :carry :grid-exponent]))

(def initial-counts
  (into {} (for [level (keys actions)]
             [level (merge (get-in data [:common :counts])
                           (get-in data [level :counts]))])))

(defn input
  "Build a counted input for one level, regenerating W from its current a."
  ([level] (input level (get initial-counts level)))
  ([level counts]
   (when-not (contains? actions level)
     (throw (ex-info "Unknown ant model level" {:level level})))
   (assoc (merge (:common data) (get data level))
          :states world/observation-order
          :observations world/observation-order
          :actions (get actions level)
          :counts counts
          :novelty (board/novelty-weights (:a counts)))))
