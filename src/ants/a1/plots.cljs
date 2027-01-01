(ns ants.a1.plots
  "Display history from the held rows. The only arithmetic on recorded values
  is the displayed action mass and net likelihood-count change."
  (:require [clojure.string :as str]))

(defn supports? [t variables policy]
  (and (:u variables)
       (= (:u variables) (nth (str/split (:action policy) #" → ") t))))

(defn- point [row round-index step-index world-at]
  (let [{:keys [t variables] :as step} (nth (:steps row) step-index)
        supporting (filter #(supports? t variables %) (:policies variables))]
    (assoc step :round-index round-index :step-index step-index :round (:round row)
           :world (world-at row step-index)
           :best (when (seq supporting) (apply max-key #(get-in % [(keyword "Q(π)") :value]) supporting))
           ;; Display the sum of the posterior numbers in the already marked rows.
           :mass (when (seq supporting)
                   (reduce + (map #(get-in % [(keyword "Q(π)") :value]) supporting))))))

(defn- timeline [rows world-at]
  (vec (for [[r row] (map-indexed vector rows)
             s (range (count (:steps row)))]
         (point row r s world-at))))

(defn step-key [{:keys [round level run t]}]
  ;; Each local run precedes the upper reading it informs.
  (if (= level "lower") [round (* 2 run) t] [round (inc (* 2 t)) 0]))

(defn aligned [baseline rows world-at]
  (let [index #(into {} (map (juxt step-key identity) (timeline % world-at)))
        left (index baseline)
        right (index rows)]
    (mapv (fn [key] [(left key) (right key)])
          (sort (into (set (keys left)) (keys right))))))

(defn- series [label read]
  {:label label :read read})

(defn- vector-chart [points key level caption path]
  (let [read (fn [p] (when (or (nil? level) (= level (:level p))) (get-in (:variables p) path)))
        labels (mapv :name (some read points))]
    {:key key :level level :caption caption :range (when (not= key "e") [0 1])
     :series (mapv (fn [i label] (series label #(get-in (read %) [i :value])))
                   (range) labels)}))

(defn- charts [points]
  (let [belief (keyword "Q(s)")
        vectors (fn [key level caption path] (vector-chart points key level caption path))]
    (concat
      [(vectors "Q(s)" "lower" "Belief during local work" [belief])
       (vectors "Q(s)" "upper" "Belief about the next station" [belief])
       (vectors "D.down" "lower" "Opening belief passed down" [:D.down :prior])
       (vectors "X" "upper" "Estimate passed up" [:X])]
      (for [[key caption] [["G" "Expected free energy"] ["G.risk" "Risk"]
                           ["G.ambiguity" "Ambiguity"] ["G.novelty" "Parameter novelty"]
                           ["G.information" "Expected information about the state"]]]
        {:key key :caption caption :series [(series key #(get-in % [:best (keyword key) :value]))]})
      [{:key "Q(π)" :caption "Posterior mass supporting the chosen action" :range [0 1]
        :series [(series "Action mass" :mass)]}
       {:key "β" :caption "Policy temperature" :series [(series "Temperature" #(get-in % [:variables :β :value]))]}
       {:key "stop" :caption "Opening uncertainty and stopping bound" :range [0 1]
        :series [(series "Uncertainty" #(get-in % [:variables :stop :value :value]))
                 (series "Bound" #(get-in % [:variables :stop :bound :value]))]}
       {:key "a" :caption "Net change in likelihood counts at each stop"
        :series [(series "Change" (fn [p]
                                   (when-let [cells (get-in p [:variables :a :changed])]
                                     (reduce + (map #(- (:after %) (:before %)) cells)))))]}]
      (for [[key label] [["c" "Preference counts"] ["d" "Opening-state counts"] ["e" "Habit counts"]]
            level ["lower" "upper"]]
        (dissoc (vectors key level (str (str/capitalize level) " · " label " after learning")
                         [(keyword key) :after]) :range))
      [{:key "world" :caption "Crumbs and Alice’s location before each action"
        :series [(series "Patch" #(get-in % [:world :stock]))
                 (series "Store" #(get-in % [:world :store]))
                 (series "Carrying" #(if (get-in % [:world :carrying]) 1 0))
                 (series "Above ground" #(if (= "above" (get-in % [:world :position])) 1 0))]}])))

(def ^:private colors ["#17684b" "#9b4826" "#32599a" "#813f7b"])
(def ^:private patterns ["" "6 3" "2 3" "8 3 2 3"])
(def ^:private svg-ns "http://www.w3.org/2000/svg")

(defn- svg! [parent tag attrs]
  (let [el (.createElementNS js/document svg-ns tag)]
    (doseq [[key value] attrs] (.setAttribute el (name key) value))
    (.appendChild parent el)
    el))

(defn- label! [parent tag class text]
  (let [el (.createElement js/document tag)]
    (set! (.-className el) class)
    (set! (.-textContent el) text)
    (.appendChild parent el)
    el))

(defn- chart-frame! [parent points caption]
  (let [svg (svg! parent "svg" {:viewBox "0 0 360 96" :role "img" :aria-label caption})
        x (fn [i] (+ 12 (* 336 (/ (+ i 0.5) (count points)))))]
    (set! (.-textContent (svg! svg "title" {})) caption)
    (doseq [[i p] (map-indexed vector points)]
      (when (zero? (:step-index p))
        (let [edge (- (x i) (/ 168 (count points)))]
          (svg! svg "line" {:class "round-edge" :x1 edge :x2 edge :y1 6 :y2 82})
          (set! (.-textContent (svg! svg "text" {:x (+ edge 3) :y 12 :class "round-label"}))
                (str "R" (:round p)))))
      (when-not (:gap? p)
        (svg! svg "line" {:class (str "plot-tick " (:level p)) :x1 (x i) :x2 (x i)
                          :y1 86 :y2 (if (= "upper" (:level p)) 95 91)})))
    {:svg svg :x x}))

(defn- value-text [label v]
  (cond (nil? v) "—"
        (= label "Carrying") (if (pos? v) "Yes" "No")
        (= label "Above ground") (if (pos? v) "Above" "Below")
        (#{"Patch" "Store"} label) (str v)
        :else (.toFixed v 3)))

(defn- path-data [values x y style]
  (str/join " " (keep-indexed (fn [i v]
                               (when (some? v)
                                 (let [previous (when (pos? i) (nth values (dec i)))
                                       half (/ 168 (count values))]
                                   (case style
                                     :strip (str "M" (- (x i) half) "," (y v) "h" (* 2 half))
                                     :stop (str "M" (- (x i) (* 0.65 half)) "," (y v) "h" (* 1.3 half))
                                     (str (if (some? previous) "L" "M") (x i) "," (y v))))))
                             values)))

(defn- draw-series! [svg points x y index {:keys [label values]} style]
  (let [color (colors index)
        dash (patterns index)]
    (svg! svg "path" {:class "plot-line" :d (path-data values x y style) :stroke color
                      :stroke-dasharray dash :fill "none"})
    (doseq [[i v] (map-indexed vector values) :when (some? v)]
      (let [stop? (and (= label "Uncertainty") (get-in points [i :variables :stop :stopped]))
          point (svg! svg "circle" {:class (if stop? "plot-point stop-point" "plot-point")
                                      :data-index i :data-series index :data-value v
                                      :cx (x i) :cy (y v) :r (if stop? 4.5 2.6) :fill color})]
        (set! (.-textContent (svg! point "title" {}))
              (str label " · " (value-text label v) (when stop? " · Stopped")))))))

(defn- label-values [series i]
  (str/join ", " (map (fn [{:keys [label values]}]
                        (str label " " (value-text label (nth values i)))) series)))

(defn- plot! [parent points {:keys [key level caption series run-label] :as chart} link! words]
  (let [card (label! parent "section" "plot" nil)
        head (label! card "h3" nil nil)
        _ (case key
            "world" (label! head "span" nil "World")
            "store" (label! head "span" nil "Store")
            (link! head key))
        _ (label! head "span" "plot-caption" caption)
        {:keys [svg x]} (chart-frame! card points caption)
        series (mapv #(assoc % :label (get words (:label %) (:label %))
                             :values (mapv (:read %) points)) series)
        values (keep identity (mapcat :values series))
        [low high] (or (:range chart) (when (seq values) [(apply min values) (apply max values)]) [0 1])
        y (fn [v] (if (= low high) 48 (- 79 (* 61 (/ (- v low) (- high low))))))
        legend (label! card "div" "plot-legend" nil)
        current (mapv (fn [i {:keys [label]}]
                        (let [item (label! legend "span" "plot-key" nil)
                              sample (label! item "span" (str "sample sample-" i) nil)]
                          (set! (.. sample -style -color) (colors i))
                          (label! item "span" "series-name" label)
                          (label! item "strong" "current-value" nil)))
                      (range) series)
        marker (when-not run-label (svg! svg "line" {:class "plot-cursor" :y1 5 :y2 96}))]
    (.setAttribute card "data-key" key)
    (when level (.setAttribute card "data-level" level))
    (when (and (seq values) (not= key "world"))
      (label! head "span" "plot-range" (if (= low high) (.toFixed low 3)
                                         (str (.toFixed low 3) " – " (.toFixed high 3)))))
    (doseq [[i line] (map-indexed vector series)]
      (let [position (if (= key "world")
                       (fn [value] (- (+ 29 (* i 17)) (* 10 (/ value (if (< i 2) (max 1 high) 1)))))
                       y)
            style (cond (= key "world") :strip (contains? #{"a" "c" "d" "e"} key) :stop)]
        (draw-series! svg points x position i line style)))
    (let [last-index (last (keep-indexed (fn [i p] (when (some? p) i)) (:values (first series))))
          text (str (when run-label (str run-label " · ")) caption " · Latest: "
                    (if last-index (label-values series last-index) "No observations"))]
      (.setAttribute svg "aria-label" text)
      (set! (.-textContent (.querySelector svg "title")) text)
      (when run-label
        (doseq [[el {:keys [label values]}] (map vector current series)]
          (set! (.-textContent el) (value-text label (when last-index (nth values last-index)))))))
    (fn [index]
      (doseq [[el {:keys [label values]}] (map vector current series)]
        (set! (.-textContent el) (value-text label (nth values index))))
      (when marker
        (.setAttribute marker "x1" (x index))
        (.setAttribute marker "x2" (x index))))))

(defn comparison! [parent pairs labels link! words]
  (let [slots (mapv #(select-keys (some identity %) [:round :level :run :t :step-index]) pairs)
        sides (mapv (fn [side]
                      (mapv (fn [slot pair] (or (nth pair side) (assoc slot :gap? true)))
                            slots pairs))
                    [0 1])
        points (mapcat identity sides)
        belief (vector-chart points "Q(s)" nil "Belief" [(keyword "Q(s)")])
        specs [belief
               {:key "G" :caption "Expected free energy of the best policy for the chosen action"
                :series [(series "G" #(get-in % [:best :G :value]))]}
               {:key "stop" :caption "Opening uncertainty and stopping bound" :range [0 1]
                :series [(series "Uncertainty" #(get-in % [:variables :stop :value :value]))
                         (series "Bound" #(get-in % [:variables :stop :bound :value]))]}
               {:key "store" :caption "Crumbs stored before this reading"
                :series [(series "Store" #(get-in % [:world :store]))]}]]
    (doseq [{:keys [series] :as chart} specs]
      (let [pair (label! parent "div" "comparison-pair" nil)
            values (for [p points {:keys [read]} series :let [v (read p)] :when (some? v)] v)
            range (or (:range chart) (when (seq values) [(apply min values) (apply max values)]) [0 1])]
        (doseq [[side points label] (map vector ["default" "changed"] sides labels)]
          (let [panel (label! pair "div" "comparison-side" nil)]
            (.setAttribute panel "data-side" side)
            (label! panel "p" "comparison-label" label)
            (plot! panel points (assoc chart :run-label label :range range)
                   link! words)))))))

(defn- axis! [parent points select!]
  (let [axis (label! parent "div" "plot-axis" nil)]
    (.setAttribute axis "aria-label" "All observations in order")
    (mapv (fn [index {:keys [round step-index level run t round-index]}]
            (let [button (label! axis "button" (str "axis-point " level) "")
                  description (str "Round " round ", " level
                                   (when (some? run) (str " run " run)) ", reading " t)]
              (set! (.-type button) "button")
              (set! (.-title button) description)
              (.setAttribute button "aria-label" description)
              (.setAttribute button "data-index" index)
              (when (zero? step-index) (.setAttribute button "data-boundary" "true"))
              (.addEventListener button "click" #(select! round-index step-index))
              button))
          (range) points)))

(defn- render! [parent rows world-at link! select! words]
  (let [points (timeline rows world-at)
        section (label! parent "div" "plot-content" nil)]
    (label! section "p" "plot-intro"
            "Each tick is one observation. Short green ticks show lower runs. Tall rust ticks show the upper level. Select a tick or a point to inspect it.")
    (let [buttons (axis! section points select!)]
      (label! section "p" "plot-note"
              "For the scores, the best policy is the one with the highest posterior among those supporting the chosen action. A dash means no value at the selected step.")
      (let [grid (label! section "div" "plot-grid" nil)
            updates (mapv #(plot! grid points % link! words) (charts points))]
        (.addEventListener grid "click"
          (fn [event]
            (when-let [target (.closest (.-target event) ".plot-point")]
              (let [index (js/Number (.getAttribute target "data-index"))
                    {:keys [round-index step-index]} (nth points index)]
                (select! round-index step-index)))))
        (fn [round step]
          (let [i (+ step (reduce + (map #(count (:steps %)) (take round rows))))]
            (doseq [button buttons] (.removeAttribute button "aria-current"))
            (.setAttribute (nth buttons i) "aria-current" "step")
            (doseq [update! updates] (update! i))))))))

(defn mount!
  "Redraw when the held rows change. Moving through an existing timeline
  changes only the cursors, selected tick and current values."
  [parent world-at link! select! words]
  (let [last-rows (atom nil)
        update! (atom nil)]
    (fn [rows round step]
      (when-not (identical? rows @last-rows)
        (let [visible (some #(seq (:steps %)) rows)]
          (set! (.-hidden parent) (not visible))
          (when-let [old (.querySelector parent ".plot-content")] (.remove old))
          (reset! last-rows rows)
          (reset! update! (when visible (render! parent rows world-at link! select! words)))))
      (when (and @update! (get-in rows [round :steps step]))
        (@update! round step)))))
