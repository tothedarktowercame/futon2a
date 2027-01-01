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
   ["a" "a"] ["c" "c"] ["d" "d"] ["e" "e"] ["η" "η"] ["ω" "ω"]])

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

(defn- raw-difference
  "One part's difference, signed so a winner-favouring value reads naturally
  ('risk was 0.31 lower', 'novelty was 0.05 higher')."
  [{:keys [winner runner]} part]
  (double
   (case part
     :risk (- (risk-key runner) (risk-key winner))
     :ambiguity (- (ambiguity-key runner) (ambiguity-key winner))
     :novelty (- (novelty-key winner) (novelty-key runner))
     :free-energy (- (:F runner) (:F winner))
     :habit 0.0)))

(def ^:private part-names
  {:risk "risk" :ambiguity "ambiguity" :novelty "novelty" :free-energy "F" :habit "habit E"})

(defn explain
  "One sentence saying why the chosen action won, comparing it with the
  runner-up by Q(π). Every number comes from the row's :variables."
  [variables rounded]
  (when-let [{:keys [winner runner parts g-gap habits] :as compared} (contributions variables)]
    (let [tolerance (Math/pow 10 (- rounded))
          number #(fixed rounded %)
          q-w (double (qpi-key winner))
          q-r (double (qpi-key runner))
          winner-name (str/capitalize (:action winner))
          runner-name (:action runner)]
      (if (<= (Math/abs (- q-w q-r)) tolerance)
        (str winner-name " and " runner-name " are tied within rounding (Q(π) "
             (number q-w) " each); their G differs by " (number (Math/abs g-gap)) ".")
        (let [primary (key (first (sort-by (comp - val) parts)))
              gap (Math/abs (raw-difference compared primary))
              clause (case primary
                       :risk (str "its risk was " (number gap) " lower")
                       :ambiguity (str "its ambiguity was " (number gap) " lower")
                       :novelty (str "its novelty was " (number gap) " higher")
                       :free-energy (str "its free energy F was " (number gap) " lower")
                       :habit (str "its habit E was stronger (" (number (:winner habits))
                                   " vs " (number (:runner habits)) ")"))
              quiet-threshold 0.02
              rest-parts (remove #(= primary %) [:risk :ambiguity :novelty])
              quiet (filter #(<= (Math/abs (raw-difference compared %)) quiet-threshold)
                            rest-parts)
              loud (remove #(<= (Math/abs (raw-difference compared %)) quiet-threshold)
                           rest-parts)
              quiet-clause (when (seq quiet)
                             (str (str/join " and " (map part-names quiet))
                                  " differ by less than " (number quiet-threshold)))
              loud-clauses (map (fn [part]
                                  (let [d (raw-difference compared part)]
                                    (str "its " (part-names part) " was " (number (Math/abs d))
                                         (if (pos? d)
                                           (if (= part :novelty) " higher" " lower")
                                           (if (= part :novelty) " lower" " higher")))))
                                loud)
              g-note (when (pos? g-gap)
                       (let [overcame (if (> (:habit parts) (:free-energy parts))
                                        (str "habit E (" (number (:winner habits))
                                             " vs " (number (:runner habits)) ")")
                                        (str "lower F (" (number (:F winner))
                                             " vs " (number (:F runner)) ")"))]
                         (str "G alone favoured " runner-name " (" (number (:G runner))
                              " vs " (number (:G winner)) "); " overcame " outweighed it.")))]
          (str winner-name " won (Q(π) " (number q-w) " vs " runner-name " " (number q-r) "): "
               clause (when (or quiet-clause (seq loud-clauses))
                        (str "; " (str/join "; " (filter some? (concat loud-clauses [quiet-clause])))))
               (if g-note (str " " g-note) ".")))))))
