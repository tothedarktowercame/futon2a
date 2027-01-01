(ns ants.a1.feed-test
  (:require [ants.a1.feed :as feed]
            [ants.a1.round :as round]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]))

(def runs (delay (let [initial (feed/start 24)
                       first-run (feed/advance initial)]
                   [initial first-run (feed/advance first-run)])))

(defn- check-distribution [xs]
  (is (< (abs (- 1.0 (reduce + (map #(get % "value") xs)))) 1e-9))
  (is (= 1 (reduce + (map #(edn/read-string (get % "exact")) xs)))))

(defn- check-step [step record]
  (let [t (get step "t")
        variables (get step "variables")
        policies (get variables "policies")
        local? (= "lower" (get step "level"))
        source (get-in record [:step t])]
    (doseq [id ["Q(s)" "Q(s).smoothed" "C" "D"]]
      (check-distribution (get variables id)))
    (doseq [action (get variables "B") row (get action "rows")]
      (check-distribution (get row "values")))
    (check-distribution (map #(get % "Q(π)") policies))
    (is (= (:posterior source) (mapv #(edn/read-string (get-in % ["Q(π)" "exact"])) policies)))
    (is (= (:G source) (mapv #(edn/read-string (get-in % ["G" "exact"])) policies)))
    (is (= (:beta source) (edn/read-string (get-in variables ["β" "exact"]))))
    (is (= (/ 1 (:beta source)) (edn/read-string (get-in variables ["γ" "exact"]))))
    (is (= (= t (:stop record)) (contains? variables "a") (contains? variables "c")
           (contains? variables "d") (contains? variables "e")))
    (is (= (some? (:action source)) (contains? variables "u")))
    (if local?
      (do
        (check-distribution (get-in variables ["D.down" "prior"]))
        (is (= (= t (:stop record)) (get-in variables ["stop" "stopped"])))
        (is (= (get-in record [:testValue t]) (edn/read-string (get-in variables ["stop" "value" "exact"]))))
        (is (= (get-in record [:rcv t :value]) (get-in variables ["o" "index"])))
        (is (not (contains? variables "X"))))
      (do
        (check-distribution (get variables "X"))
        (doseq [row (get variables "A")] (check-distribution (get row "values")))
        (is (= (get-in record [:rcv t :likelihood])
               (mapv #(edn/read-string (get % "exact")) (get variables "ξ"))))
        (is (not-any? #(contains? variables %) ["o" "stop" "D.down"]))))))

(deftest live-rows-follow-the-records
  (let [[initial one two] @runs]
    (is (= 0 (:round initial)))
    (is (nil? (:previous initial)))
    (doseq [[n run stops] [[1 one [1 1 0]] [2 two [2 2 2]]]]
      (let [row (:row run)
            steps (get row "steps")
            records (get-in run [:previous :records])
            expected (mapcat (fn [i stop]
                               (conj (mapv #(vector "lower" i %) (range (inc stop))) ["upper" nil i]))
                             (range) stops)]
        (is (= "ok" (get row "status")))
        (is (= "valid" (get-in row ["check" "status"])))
        (is (= [24 n "Alice"] (mapv row ["seed" "round" "name"])))
        (is (= row (json/read-str (json/write-str row))))
        (is (= expected (map #(mapv % ["level" "run" "t"]) steps)))
        (is (= stops (mapv :stop (:lower records))))
        (is (= (mapv #(get % "action") (get row "events"))
               (keep #(get-in % ["variables" "u"]) steps)))
        (doseq [step steps]
          (check-step step (if-let [i (get step "run")] (get-in records [:lower i]) (:upper records))))
        (is (every? pos? (map (get row "timings") ["round" "check" "display"])))))
    (is (= (get-in one [:row "after"]) (get-in two [:row "before"])))
    (is (= [36/88 15/88 22/88 15/88]
           (mapv #(edn/read-string (get % "exact"))
                 (get-in one [:row "steps" 0 "variables" "D.down" "prior"]))))))

(deftest bad-counts-and-refusals-release-no-timeline
  (let [[initial one] @runs
        changed (update-in (:previous one) [:counts :lower :d 0] + 1/256)
        row (feed/row (:config initial) changed initial)]
    (is (= "invalid" (get row "status")))
    (is (= "failed" (get-in row ["check" "parts" "chains" "status"])))
    (is (= "outgoing-counts" (get-in row ["check" "parts" "chains" "reason"])))
    (is (= [] (get row "events") (get row "steps")))
    (is (= row (json/read-str (json/write-str row))))
    (doseq [status [:refused :indeterminate]]
      (let [run (with-redefs [round/run-round (fn [& _] {:status status :reason :planted})]
                  (feed/advance one))]
        (is (= (dissoc one :row) (dissoc run :row)))
        (is (= (name status) (get-in run [:row "status"])))
        (is (= "planted" (get-in run [:row "reason"])))
        (is (= [] (get-in run [:row "steps"]) (get-in run [:row "events"])))))))

(deftest default-rows-match-the-committed-trace
  (let [[initial one two] @runs
        excluded ["timings" "computed-at" "engine" "settings"]]
    (doseq [run [one two]]
      (let [row (:row run)
            path (str "test/resources/ants/a1/row-seed24-round" (:round run) ".json")
            stored (json/read-str (slurp path))]
        (is (= (apply dissoc stored excluded) (apply dissoc row excluded)))
        (is (= (:config initial) (:config run)))
        (is (= (get-in one [:row "settings"]) (get row "settings")))
        (is (not (contains? row "changed")))))
    (let [settings (get-in one [:row "settings"])
          upper (get settings "upper")
          lower (get settings "lower")]
      (is (= ["4/1" "1/1" "2/1" "1/1"] (get upper "d")))
      (is (= ["1/1" "6/1" "6/1" "2/1"] (get lower "c")))
      (is (= ["2/1" "3/1" "1/1" "2/1"] (get lower "e")))
      (is (= (vec (repeat 4 "8/1")) (get-in upper ["a" "diagonal"])))
      (is (= (vec (repeat 4 ["1/1" "1/1" "1/1"])) (get-in upper ["a" "off-diagonal"])))
      (is (= "1/1" (get upper "beta-prior")))
      (is (= "1/8" (get lower "stop-bound")))
      (is (not (contains? upper "stop-bound")))
      (is (= "1/4" (get-in lower ["rates" "eta-a"])))
      (is (= "255/256" (get-in upper ["rates" "omega-e"]))))))

(deftest every-variable-links-to-the-supplement
  (let [file (io/file "../futon2/holes/wm-aif-variables.json")]
    (if (.exists file)
      (let [entries (get (json/read-str (slurp file)) "variables")
            cards (into {} (map (juxt #(get % "id") identity)) entries)
            variables (for [run (rest @runs) step (get-in run [:row "steps"])] (get step "variables"))
            ids (set (mapcat (fn [v] (concat (keys (dissoc v "policies"))
                                            (keys (dissoc (first (get v "policies")) "action")))) variables))]
        (is (= #{"o" "Q(s)" "Q(s).smoothed" "A" "B" "C" "D" "D.down" "E" "F" "G"
                 "G.risk" "G.ambiguity" "G.novelty" "G.information" "Q(π)" "u" "β" "γ"
                 "X" "ξ" "stop" "a" "c" "d" "e"} ids))
        ;; Like board-tutorial, γ links to β, whose symbol names both.
        (is (re-find #"γ" (get-in cards ["β" "symbol"])))
        (doseq [id ids] (is (contains? cards (if (= "γ" id) "β" id)) id)))
      (println "Skipping supplement lookup because wm-aif-variables.json is absent."))))
