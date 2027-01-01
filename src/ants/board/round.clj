(ns ants.board.round
  "Workers decide in parallel from the round-start board. They cannot sense
  marks laid earlier in this round. Checks and changes run in roster order."
  (:require [ants.board.model :as model]
            [ants.board.turn :as turn]
            [ants.board.world :as world]
            [clojure.string :as str])
  (:import [java.util.concurrent Callable Executors]))

(def ^:dynamic *decision-threads*
  "Use one thread per worker by default, capped at six."
  6)

(defn release-order
  "Each worker decides from the board at round start, before any new marks. The world applies moves in roster order, then ages the marks."
  [{:keys [config]}]
  (vec (take (:ant-count config) (:names config))))

(defn- prepare [world ant previous]
  (let [started (System/nanoTime)
        proposal (if (:record previous)
                   (turn/prepare-advance world ant previous (:prepared previous))
                   (turn/prepare-move world ant (get previous :counts model/initial-counts)))]
    {:proposal proposal :elapsed (- (System/nanoTime) started)}))

(defn- proposals [world workers order]
  (let [pool (Executors/newFixedThreadPool (min 6 *decision-threads* (count order)))]
    (try
      (let [jobs (mapv (fn [ant]
                         (.submit pool ^Callable #(prepare world ant (get workers ant))))
                       order)]
        (mapv #(.get %) jobs))
      (finally (.shutdownNow pool)))))

(defn run-round
  "Prepare all decisions from one snapshot, publish in roster order and tick once.
  Pass the preceding round's :workers map or {} for fresh workers.
  A fresh entry can supply :counts. A stopped result can supply a :prepared
  successor input for verification. A failure retains the last worker state."
  ([world] (run-round world {}))
  ([world workers]
   (let [order (release-order world)
         start {:world world :workers workers :moves {} :failures {}
                :order order :rule (select-keys (meta #'release-order) [:name :doc])}
         result (reduce
                 (fn [{current :world :as round} [ant {:keys [proposal elapsed]}]]
                   (let [previous (get workers ant)
                         cue (world/sense world ant)
                         started (System/nanoTime)
                         move (turn/commit-proposal world current ant previous proposal)
                         ms (quot (+ elapsed (- (System/nanoTime) started)) 1000000)
                         outcome (assoc (dissoc move :world) :cue cue)
                         round (assoc-in round [:moves ant] (assoc outcome :ms ms))]
                     (if (= :ok (:status move))
                       (-> round
                           (assoc :world (:world move))
                           (assoc-in [:workers ant] outcome))
                       (assoc-in round [:failures ant] (select-keys outcome [:status :reason])))))
                 start (map vector order (proposals world workers order)))]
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
                     (cond-> {:name (str/capitalize (name ant)) :cell at :cargo cargo :heading dir
                              :action (when (= :ok (:status move)) (name (:action move)))}
                       (:cue-change move) (assoc :cue-change (:cue-change move)))))
                 order)}))
