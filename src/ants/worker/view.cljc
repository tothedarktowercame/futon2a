(ns ants.worker.view
  "The display contract shared by the browser and the JVM tests.")

(def supplement "https://zone.hyperreal.enterprises/wip/wm-lean-supplement.html")

(def groups
  [["Perception"
    [[:o "o" "Cue from Alice’s sensor"]
     [:s "s" "Actual tile, cargo and delivery"]
     [:belief "Belief" "State probabilities by plan"]]]
   ["Model"
    [[:A "A" "Cue probabilities by state"]
     [:B "B" "Next state by action and starting state"]
     [:C "C" "Preferred cues, favoring delivery"]
     [:D "D" "Starting state probabilities"]
     [:E "E" "Habit weights for each plan"]]]
   ["Plan scores"
    [[:F "F" "How well each plan explains cues so far"]
     [:G "G" "Expected cost of the remaining moves"]
     [:G.risk "Risk" "Mismatch with preferred cues"]
     [:G.ambiguity "Ambiguity" "Uncertainty about the next cue"]
     [:G.novelty "Novelty" "Credit for rare state and cue pairs"]]]
   ["Decision & learning"
    [[:policy-posterior "Policy posterior" "Probability of each plan"]
     [:action "Action" "Move chosen from the plan probabilities"]
     [:precision "Precision" "β and its reciprocal γ, policy precision"]
     [:learning-counts "Learning counts" "A, C, D and E before and after the trial"]]]])

(def ids (set (for [[_ rows] groups [id] rows] id)))

(defn steps
  "Accept a complete, checked JSON projection or return nil."
  [{:keys [seed verdict steps]}]
  (when (and (string? seed)
             (= {:run "valid" :QCountsValid "valid"} verdict)
             (vector? steps) (= 3 (count steps))
             (every? (fn [[t {:keys [variables] :as frame}]]
                       (and (= t (:t frame))
                            (= ids (set (keys variables)))
                            (#{"home" "food"} (get-in variables [:s :tile]))
                            (string? (:o variables))
                            (if (= t 2)
                              (and (nil? (:action variables)) (map? (:learning-counts variables)))
                              (#{"forage" "return"} (:action variables)))))
                     (map-indexed vector steps)))
    steps))

(defn snapshot [episode]
  (assoc episode :mode "Replay of a server-checked episode" :worker "Alice"))

(defn advance [index frames]
  (min (inc index) (dec (count frames))))
