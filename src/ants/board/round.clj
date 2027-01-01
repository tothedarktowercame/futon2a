(ns ants.board.round
  "One sequential round of independent, checked worker trials."
  (:require [ants.board.model :as model]
            [ants.board.turn :as turn]
            [ants.board.world :as world]
            [clojure.string :as str]))

(defn release-order
  "The world releases workers in the supplied roster order, once each, before aging the marks."
  [{:keys [config]}]
  (vec (take (:ant-count config) (:names config))))

(defn- worker-turn [world ant previous]
  (cond
    (nil? previous) (turn/move world ant model/initial-counts)
    (and (contains? previous :counts) (not (contains? previous :record)))
    (turn/move world ant (:counts previous))
    :else (turn/advance world ant previous (:prepared previous))))

(defn run-round
  "Run one turn per named worker and tick once.
  Pass the preceding round's :workers map or {} for fresh workers.
  A fresh entry can supply :counts. A stopped result can supply a :prepared
  successor input for verification. A failure retains the last worker state."
  ([world] (run-round world {}))
  ([world workers]
   (let [order (release-order world)
         start {:world world :workers workers :moves {} :failures {}
                :order order :rule (select-keys (meta #'release-order) [:name :doc])}
         result (reduce
                 (fn [{:keys [world workers] :as round} ant]
                   (let [previous (get workers ant)
                         cue (world/sense world ant)
                         old (get-in previous [:record :step 1 :obs])
                         started (System/nanoTime)
                         move (worker-turn world ant previous)
                         elapsed (quot (- (System/nanoTime) started) 1000000)
                         outcome (cond-> (assoc (dissoc move :world) :cue cue)
                                   (and (some? old) (not= old cue))
                                   (assoc :cue-change {:old old :new cue}))
                         round (assoc-in round [:moves ant] (assoc outcome :ms elapsed))]
                     (if (= :ok (:status move))
                       (-> round
                           (assoc :world (:world move))
                           (assoc-in [:workers ant] outcome))
                       (assoc-in round [:failures ant] (select-keys outcome [:status :reason])))))
                 start order)]
     (update result :world world/tick))))

(defn frame
  "Project a completed round into the board viewer's post-tick frame."
  [{:keys [world order moves]}]
  (let [{:keys [config home round stocks marks workers]} world
        [width height] (:size config)]
    {:width width :height height :home home :round round
     :food (mapv (fn [[cell stock]] {:cell cell :stock stock}) (sort-by key stocks))
     :marks (mapv (fn [[cell {:keys [toward life]}]]
                    {:cell cell :arrow (mapv - toward cell)
                     :strength (double (/ life (:mark-lifetime config)))})
                  (sort-by key marks))
     :ants (mapv (fn [ant]
                   (let [{:keys [at cargo dir]} (get workers ant)
                         move (get moves ant)]
                     {:name (str/capitalize (name ant)) :cell at :cargo cargo :heading dir
                      :action (when (= :ok (:status move)) (name (:action move)))}))
                 order)}))
