(ns ants.a1.feed
  "Checked display rows and a value-based, one-round-at-a-time run for Alice."
  (:require [ants.a1.check :as check]
            [ants.a1.information :as information]
            [ants.a1.model :as model]
            [ants.a1.round :as round]
            [ants.a1.world :as world]
            [ants.worker.board-feed :as board]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [java.time Instant]))

(defn start
  "An opening snapshot. No trials are run until advance."
  ([seed] (start (model/default-configuration) seed))
  ([config seed]
   {:config config :world (world/start seed) :counts (model/initial-counts config)
    :next-reading 0 :round 0}))

(def ^:private labels (mapv name world/observation-order))

(defn- fraction [x]
  (if (ratio? x) (str x) (str x "/1")))

(defn- level-settings [config level]
  (let [{:keys [counts rates beta-prior stop-test]} (model/input config level)
        {:keys [a c d e]} counts]
    ;; Preserve every cell, even when a caller changes a single sensor entry.
    (cond-> {:c (mapv fraction c) :d (mapv fraction d) :e (mapv fraction e)
             :a {:diagonal (mapv #(fraction (get-in a [% %])) (range (count a)))
                 :off-diagonal (mapv (fn [i row]
                                       (mapv fraction (concat (take i row) (drop (inc i) row))))
                                     (range) a)}
             :beta-prior (fraction beta-prior)
             :rates (update-vals rates fraction)}
      stop-test (assoc :stop-bound (fraction (:bound stop-test))))))

(defn- exact [x]
  {:value (double x) :exact (fraction x)})

(defn- interval [{:keys [lo hi]}]
  {:value (double (/ (+ lo hi) 2)) :lo (fraction lo) :hi (fraction hi)})

(defn- labelled [names xs]
  (mapv (fn [label x] (assoc (exact x) :name label)) names xs))

(defn- distribution [xs]
  (labelled labels xs))

(defn- matrix [rows]
  (mapv (fn [state row] {:state state :values (distribution row)}) labels rows))

(defn- policy-names [actions policies]
  (mapv #(str/join " → " (map (comp name actions) %)) policies))

(defn- policy-values [step display names]
  (mapv (fn [i label]
          (let [info (get-in display [:policies i :information])]
            (cond-> {"action" label "Q(π)" (exact (get-in step [:posterior i]))}
              info (assoc "F" (interval (get-in step [:F i :engine-interval]))
                          "G" (exact (get-in step [:G i]))
                          "G.risk" (interval (get-in step [:risk i :engine-interval]))
                          "G.ambiguity" (interval (get-in step [:ambiguity i :engine-interval]))
                          "G.novelty" (exact (get-in step [:novelty i :value]))
                          "G.information" (interval info)))))
        (range) names))

(defn- changed-cells [before after]
  (vec (for [[state old new] (map vector labels before after)
             [cue b a] (map vector labels old new)
             :when (not= b a)]
         {:state state :cue cue :before (double b) :after (double a)
          :before-exact (fraction b) :after-exact (fraction a)})))

(defn- changes [record policies]
  (let [{:keys [aBefore aAfter cBefore cAfter]} (:wholeCounts record)]
    {"a" {:changed (changed-cells aBefore aAfter)}
     "c" {:before (distribution cBefore) :after (distribution cAfter)}
     "d" {:before (distribution (:dBefore record)) :after (distribution (:dAfter record))}
     "e" {:before (labelled policies (:eBefore record))
          :after (labelled policies (:eAfter record))}}))

(defn- stop-value [record t]
  (let [value (get-in record [:testValue t])
        bound (:testBound record)
        stopped (= t (:stop record))]
    {:stopped stopped :statistic (name (:testStatistic record))
     :value (exact value) :bound (exact bound)
     :reason (cond (not stopped) "continue"
                   (<= value bound) "stopped-by-test"
                   :else "stopped-at-horizon")}))

(defn- downward [record run]
  {:prior (distribution (:dHanded record))
   :source (if (zero? run) {:level "upper" :field "D"}
               {:level "upper" :field "predictedNext" :t (dec run)})})

(defn- variables [record display run]
  (let [t (:time display)
        step (get-in record [:step t])
        receipt (get-in record [:rcv t])
        local? (some? run)
        actions (if local? world/lower-actions world/upper-actions)
        policies (policy-names actions (:policy step))
        cue (:value receipt)
        beta (:beta step)
        common {"Q(s)" (distribution (:stateEstimate step))
                "Q(s).smoothed" (distribution (get-in record [:smoothed t]))
                "B" (mapv (fn [action rows] {:action (name action) :rows (matrix rows)})
                          actions (:B step))
                "C" (distribution (get-in step [:C t]))
                "D" (distribution (:D step))
                "E" (labelled policies (mapv :value (:E step)))
                "policies" (policy-values step display policies)
                "β" (exact beta)
                ;; The board shows the reciprocal representation of the same
                ;; recorded precision. It has no separate supplement card.
                "γ" (exact (/ 1 beta))}]
    (cond-> common
      local? (assoc "o" {:index cue :name (labels cue)}
                    "A" (distribution (mapv #(nth % cue) (:A step)))
                    "D.down" (downward record run)
                    "stop" (stop-value record t))
      (not local?) (assoc "A" (matrix (:A step))
                          "X" (distribution (:xi receipt))
                          "ξ" (distribution (:likelihood receipt)))
      (some? (:action step)) (assoc "u" (name (actions (:action step))))
      (= t (:stop record)) (merge (changes record policies)))))

(defn- observations [record display run]
  (mapv (fn [step]
          (cond-> {:level (if (some? run) "lower" "upper") :t (:time step)
                   :variables (variables record step run)}
            (some? run) (assoc :run run)))
        (:steps display)))

(defn- timeline [{:keys [lower upper]}]
  (let [up (observations upper (information/display-record upper) nil)]
    (vec (mapcat (fn [run record]
                   (conj (observations record (information/display-record record) run)
                         (nth up run)))
                 (range) lower))))

(defn- snapshot [{:keys [at cargo stock store]}]
  {:position (name at) :carrying cargo :stock stock :store store})

(defn- json-data [value]
  (walk/postwalk (fn [x]
                   (cond (keyword? x) (name x)
                         (ratio? x) (fraction x)
                         (set? x) (vec (sort-by str x))
                         :else x))
                 value))

(defn- measured [f]
  (let [started (System/nanoTime) result (f)]
    [result (/ (- (System/nanoTime) started) 1e6)]))

(defn row
  "Project a finished round against its opening snapshot or preceding round.
  Only a successful independent audit releases the timeline and events."
  [config result previous]
  (let [previous (or (:previous previous) previous (start config (get-in result [:world :seed])))
        before (:world previous)
        base {:seed (:seed before) :round (inc (:round previous)) :name "Alice"
              :settings {:upper (level-settings config :upper) :lower (level-settings config :lower)}
              :before (snapshot before) :after (snapshot before) :events [] :steps []
              :timings (if-let [ms (get-in result [:timings :round-ms])] {:round ms} {})}
        projection
        (if (not= :ok (:status result))
          (assoc base :status (:status result) :reason (:reason result))
          (let [[audit check-ms] (measured #(check/check-round config previous result))
                checked (-> base (assoc :check audit) (assoc-in [:timings :check] check-ms))]
            (if (= :valid (:status audit))
              (let [[steps display-ms] (measured #(timeline (:records result)))]
                (-> checked
                    (assoc :status :ok :after (snapshot (:world result))
                           :events (:events result) :steps steps)
                    (assoc-in [:timings :display] display-ms)))
              (assoc checked :status :invalid :reason :independent-check-failed))))
        engine (#'board/engine-revision)]
    (json-data (cond-> (assoc projection :computed-at (str (Instant/now)))
                 engine (assoc :engine engine)))))

(defn advance
  "Run exactly one round, returning a new snapshot with :row and the last
  checked :previous for continuation. A failed round leaves the opening intact."
  [{:keys [config world counts next-reading previous] :as run}]
  (let [result (if previous
                 (round/run-round config previous)
                 (round/run-round config world (:upper counts) (:lower counts) next-reading))
        shown (row config result (or previous run))]
    (if (= "ok" (get shown "status"))
      (assoc (select-keys result [:world :counts :next-reading]) :config config
             :round (get shown "round") :previous (assoc result :round (get shown "round")) :row shown)
      (assoc run :row shown))))
