(ns ants.worker.board-fixture
  "Scripted worlds for the isolated drawing test."
  (:require [ants.board.world :as world]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- project [{:keys [config home round stocks marks workers]} pairs]
  (let [[width height] (:size config)
        actions (into {} pairs)]
    {:width width :height height :home home :round round
     :food (mapv (fn [[cell stock]] {:cell cell :stock stock}) (sort-by key stocks))
     :marks (mapv (fn [[cell {:keys [toward life]}]]
                    {:cell cell :arrow (mapv - toward cell)
                     :strength (double (/ life (:mark-lifetime config)))})
                  (sort-by key marks))
     :ants (mapv (fn [id]
                   (let [{:keys [at cargo dir]} (get workers id)]
                     (cond-> {:name (str/capitalize (name id)) :cell at
                              :cargo cargo :heading dir}
                       (actions id) (assoc :action (name (actions id))))))
                 (take (:ant-count config) (:names config)))}))

(defn- frames [options script]
  (let [initial (world/board 42 options)]
    (loop [state initial, steps script, result [(project initial [])]]
      (if-let [pairs (first steps)]
        (let [next-state (:world (world/play-round state pairs))]
          (recur next-state (rest steps) (conj result (project next-state pairs))))
        result))))

(defn fixtures []
  (let [small (frames {:size [7 7]}
                      [[[:alice :exploit] [:anna :exploit]]
                       [[:alice :return] [:anna :explore]]
                       [[:alice :follow] [:anna :explore]]])
        explore [[:alice :explore] [:anna :explore] [:amelia :explore]
                 [:ava :explore] [:aurora :explore] [:abigail :explore]]
        return [[:anna :return] [:aurora :return]]
        large (frames {:size [15 15] :ant-count 6}
                      [explore explore explore return return return
                       [[:anna :follow] [:aurora :explore]]])]
    {:small small :large large
     :invalid [(assoc-in (first small) [:ants 0 :cell] [7 3])]}))

(defn write! [_]
  (let [dir (io/file "target/board-view")]
    (.mkdirs dir)
    (doseq [file ["index.html" "board.css"]]
      (with-open [in (io/input-stream (io/resource (str "ants/board-view/" file)))]
        (io/copy in (io/file dir file))))
    (spit (io/file dir "frames.json") (json/write-str (fixtures)))))
