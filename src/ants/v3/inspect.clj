(ns ants.v3.inspect
  "Inspection trace for a fixed command list. No planner or engine."
  (:require [ants.v3.reader :as reader]
            [ants.v3.world :as world]))

(def commands [:north :east :take :unlock :south :west :drop :west :north :take :unlock])

(defn play [seed commands]
  (loop [state (world/new-world seed) step 0 pending (seq commands) trace []]
    (if-let [reason (or (world/done? state) (when-not pending :budget-exhausted))]
      {:termination reason :moves step :trace trace}
      (let [command (first pending)
            {after :world effect :effect} (world/enact state command)
            sentence (world/describe after step)]
        (recur after (inc step) (next pending)
               (conj trace {:step step :command command :effect effect
                            :sentence sentence :observation (reader/read-reply sentence)
                            :reader-version reader/reader-version}))))))

(defn -main [& [seed]]
  (let [{:keys [trace] :as run} (play (if seed (Long/parseLong seed) 0) commands)]
    (doseq [row trace] (prn row))
    (prn (dissoc run :trace))))
