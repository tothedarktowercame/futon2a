(ns ants.worker.board-sparklines
  "Scalar series of the board feed's AIF variables over rounds, shared by the
  board page (ClojureScript) and its JVM tests.

  A quantity is a variable id string (\"Q(s)\", \"β\", \"a\", \"c\", \"d\", \"e\")
  or [id action] for a per-policy value (\"G\", \"Q(π)\", \"F\", \"G.risk\",
  \"G.ambiguity\", \"G.novelty\"). Rounds are the feed rows the page holds, in
  round order; a round where the ant has no variables (refused or
  indeterminate turn) leaves a gap (nil), not a zero.")

(defn- policy-value
  "The value of variable ID for the policy named ACTION, or nil."
  [id action variables]
  (some (fn [policy]
          (when (= action (:action policy))
            (get policy (keyword id))))
        (:policies variables)))

(defn extract
  "The scalar one round's :variables carries for QUANTITY, nil when the round
  has no variables or no such value.

  \"Q(s)\" is the belief value of the ant's most likely state; \"a\" is the sum
  of the changed cells' increments; \"c\", \"d\", \"e\" are the totals of the
  after-vectors; \"β\" is the precision."
  [quantity variables]
  (when (map? variables)
    (if (vector? quantity)
      (policy-value (first quantity) (second quantity) variables)
      (case quantity
        "Q(s)" (when-let [dist (seq (get variables (keyword "Q(s)")))]
                 (reduce max (map :value dist)))
        "β" (:β variables)
        "a" (when-let [a (:a variables)]
              (reduce + 0 (map (fn [{:keys [before after]}]
                                 (- (double after) (double before)))
                               (:changed a))))
        ("c" "d" "e") (when-let [after (:after (get variables (keyword quantity)))]
                        (reduce + 0 (map :value after)))
        nil))))

(defn series
  "ANT's values for QUANTITY over ROUNDS in round order, one {:round :value}
  per round; :value is nil for a gap round (refused or indeterminate turn, or
  a missing cell)."
  [quantity rounds name]
  (mapv (fn [{:keys [workers revision]}]
          {:round revision
           :value (extract quantity (:variables (first (filter #(= name (:name %)) workers))))})
        rounds))

(defn truncate
  "The series up to and including the round at zero-based INDEX of ROUNDS:
  stepping back shows only what was known then."
  [quantity rounds name index]
  (series quantity (take (inc index) rounds) name))

(defn extent
  "The [min max] of the non-nil values across SERIES-LIST (a sequence of
  series), nil when every value is a gap."
  [series-list]
  (let [values (into [] (comp (mapcat identity) (keep :value)) series-list)]
    (when (seq values)
      [(reduce min values) (reduce max values)])))
