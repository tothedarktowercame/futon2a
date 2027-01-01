(ns ants.worker.board-tutorial
  "Pure explanation and supplement-link metadata for the per-turn variable
  panel. Shared by the board page (ClojureScript) and its JVM tests.

  The sentence follows the engine's posterior: Q(π) ∝ E · exp(−(G/β) − F)
  with G = risk + ambiguity − novelty
  (futon2/generic/src/futon2/aif/generic/posterior.clj policy-weight,
  policy-exponent; efe.clj policy-efe)."
  (:require [clojure.string :as str]))

(def supplement-url "/wip/wm-lean-supplement.html")

(def variable-links
  "Panel label → supplement variable id (futon2 holes/wm-aif-variables.json).
  γ has no card of its own; it links to β's."
  [["o" "o"] ["A" "A"] ["Q(s)" "Q(s)"] ["C" "C"] ["D" "D"] ["E" "E"]
   ["u" "u"] ["F" "F"] ["G" "G"] ["G.risk" "G.risk"] ["G.ambiguity" "G.ambiguity"]
   ["G.novelty" "G.novelty"] ["Q(π)" "Q(π)"] ["β" "β"] ["γ" "β"]
   ["a" "a"] ["c" "c"] ["d" "d"] ["e" "e"] ["η" "η"] ["ω" "ω"]
   ["B" "B"] ["X" "X"] ["D.down" "D.down"] ["ξ" "ξ"] ["stop" "stop"]
   ["Q(s).smoothed" "Q(s).smoothed"] ["G.information" "G.information"]])

(def ^:private risk-key (keyword "G.risk"))
(def ^:private ambiguity-key (keyword "G.ambiguity"))
(def ^:private novelty-key (keyword "G.novelty"))
(def ^:private qpi-key (keyword "Q(π)"))

(defn fixed
  "Format x with the feed's rounding (six decimal places by default)."
  [rounded x]
  #?(:clj (format (str "%." rounded "f") (double x))
     :cljs (.toFixed (double x) rounded)))

(defn contributions
  "The log-weight decomposition of the winner's lead over the runner-up, from
  one worker row's :variables. Per the engine, each policy's unnormalised
  weight is E·exp(−(G/β)−F), so the winner's log-weight lead splits as
    log(w_w/w_r) = (risk_r−risk_w)/β + (amb_r−amb_w)/β + (nov_w−nov_r)/β
                   + (F_r−F_w) + log(E_w/E_r)."
  [variables]
  (let [policies (:policies variables)
        beta (double (:β variables))
        habits (into {} (map (juxt :name :value)) (:E variables))
        winner (first (filter #(= (:u variables) (:action %)) policies))
        runner (->> policies
                    (remove #(= (:u variables) (:action %)))
                    (sort-by (fn [p] (- (double (qpi-key p)))))
                    first)]
    (when (and winner runner (pos? beta))
      (let [lead (fn [k] (- (double (k runner)) (double (k winner))))
            e-w (double (get habits (:action winner) 1))
            e-r (double (get habits (:action runner) 1))]
        {:winner winner
         :runner runner
         :habits {:winner e-w :runner e-r}
         :parts {:risk (/ (lead risk-key) beta)
                 :ambiguity (/ (lead ambiguity-key) beta)
                 :novelty (/ (- (lead novelty-key)) beta)
                 :free-energy (lead :F)
                 :habit (if (and (pos? e-w) (pos? e-r)) (Math/log (/ e-w e-r)) 0.0)}
         :g-gap (- (double (:G winner)) (double (:G runner)))}))))

(def ^:private part-names
  {:risk "risk" :ambiguity "ambiguity" :novelty "novelty" :free-energy "F" :habit "habit E"})

(def ^:private shown-decimals
  "The sentence is read, not checked: three decimals. The table keeps the feed's six."
  3)

(defn- direction
  "How the winner's value compares with the runner-up's, in words."
  [{:keys [winner runner habits]} part]
  (let [[w r] (case part
                :risk [(risk-key winner) (risk-key runner)]
                :ambiguity [(ambiguity-key winner) (ambiguity-key runner)]
                :novelty [(novelty-key winner) (novelty-key runner)]
                :free-energy [(:F winner) (:F runner)]
                :habit [(:winner habits) (:runner habits)])
        d (- (double w) (double r))]
    (str (part-names part) " " (fixed shown-decimals (Math/abs d)) (if (pos? d) " higher" " lower"))))

(defn explain
  "One sentence saying why the chosen action won, comparing it with the
  runner-up by Q(π). Each difference is sorted by the way it moves the
  winner's log-weight under the engine's formula: for it, or against it.
  Every number comes from the row's :variables."
  [variables rounded]
  (when-let [{:keys [winner runner parts g-gap] :as compared} (contributions variables)]
    (let [tolerance (Math/pow 10 (- rounded))
          number #(fixed shown-decimals %)
          q-w (double (qpi-key winner))
          q-r (double (qpi-key runner))
          winner-name (str/capitalize (:action winner))
          runner-name (:action runner)]
      (if (<= (Math/abs (- q-w q-r)) tolerance)
        (str winner-name " and " runner-name " are tied within rounding (Q(π) "
             (number q-w) " each); their G differs by " (number (Math/abs g-gap)) ".")
        (let [ordered (sort-by (comp - #(Math/abs (double %)) val) parts)
              side (fn [pred] (->> ordered
                                   (filter #(and (> (Math/abs (double (val %))) tolerance) (pred (val %))))
                                   (map #(direction compared (key %)))))
              for-it (side pos?)
              against (side neg?)
              beta (double (:β variables))]
          (str winner-name " won (Q(π) " (number q-w) " vs " runner-name " " (number q-r) "). "
               "For it: " (str/join ", " for-it) "."
               (when (seq against) (str " Against it: " (str/join ", " against) "."))
               " Net G " (number (Math/abs g-gap)) (if (pos? g-gap) " higher" " lower")
               (when (not= 1.0 beta) (str ", which Q(π) divides by β " (number beta)))
               (when (pos? g-gap) (str "; G alone favoured " runner-name))
               "."))))))
