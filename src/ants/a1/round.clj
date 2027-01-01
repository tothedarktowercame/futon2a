(ns ants.a1.round
  "One upper trial with a stopped lower trial at each observation.
  Each level checks its own rounded count seams before publishing a round."
  (:require [ants.a1.carry :as carry]
            [ants.a1.link :as link]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.world :as world]
            [futon2.aif.generic.trial :as trial]))

(defn- check-trace [start events expected]
  (loop [current start, remaining events]
    (if-let [event (first remaining)]
      (let [[after replayed] (world/act current (:action event))]
        (if (= replayed (dissoc event :level :turn :step))
          (recur after (rest remaining))
          {:status :refused :reason :event-mismatch :turn (:turn event) :step (:step event)}))
      (when-not (= current expected)
        {:status :refused :reason :world-mismatch}))))

(defn- check-joins [priors lowers upper]
  (let [down (link/check-handoffs priors upper)
        receipts (:rcv upper)]
    (cond
      (not= :ok (:status down)) down
      (not= priors (mapv :dHanded lowers)) {:status :refused :reason :lower-prior-mismatch}
      (not= (count lowers) (count receipts)) {:status :refused :reason :receipt-count-mismatch}
      :else (some #(when-not (= :ok (:status %)) %)
                  (map link/check-upward lowers receipts)))))

(defn- finish [config start state {:keys [world events priors records] :as result}]
  (let [{:keys [status record verdict] :as finished} (link/finish-upper state)]
    (if (= :ok status)
      (or (check-joins priors (:lower records) record)
          (check-trace start events world)
          (let [next (carry/advance config (get-in result [:stopped :upper]) finished)]
            (if (not= :ok (:status next))
              (assoc next :level :upper)
              (-> result
                  (assoc :status :ok :receipts (:rcv record) :carry (get-in config [:common :carry]))
                  (assoc-in [:records :upper] record)
                  (assoc-in [:verdicts :upper] verdict)
                  (assoc-in [:stopped :upper] finished)
                  (assoc-in [:chains :upper] (:chain next))
                  (assoc-in [:counts :upper] (:counts next))))))
      finished)))

(defn- add-local [result local prior turn elapsed next]
  (let [events (map-indexed (fn [step event]
                              (assoc event :level :lower :turn turn :step step))
                            (:events local))]
    (-> result
        (assoc :world (:world local) :next-reading (:next-reading local))
        (assoc-in [:counts :lower] (:counts next))
        (assoc-in [:stopped :lower] local)
        (update-in [:chains :lower] conj (:chain next))
        (update :events into events)
        (update :priors conj prior)
        (update-in [:records :lower] conj (:record local))
        (update-in [:verdicts :lower] conj (:verdict local))
        (update-in [:timings :lower-ms] conj elapsed))))

(defn- run-trials [config start upper-counts lower-counts reading stopped]
  (loop [state (trial/begin (model/input config :upper upper-counts))
         prior (link/first-prior config upper-counts)
         result {:world start :counts {:lower lower-counts} :next-reading reading
                 :stopped stopped :chains {:lower []}
                 :events [] :priors [] :records {:lower []} :verdicts {:lower []}
                 :timings {:lower-ms []}}]
    (cond
      (not= :ok (:status state)) state
      (map? prior) prior
      :else
      (let [turn (count (:priors result))
            started (System/nanoTime)
            local (lower/run config (:world result) (get-in result [:counts :lower])
                             prior (:next-reading result))
            next (when (= :ok (:status local))
                   (carry/advance config (get-in result [:stopped :lower]) local))
            elapsed (/ (- (System/nanoTime) started) 1e6)]
        (cond
          (not= :ok (:status local)) local
          (not= :ok (:status next)) (assoc next :level :lower :turn turn)
          :else
          (let [after (add-local result local prior turn elapsed next)
                ;; Only the estimate and its evidence of certification cross the link.
                message (assoc (select-keys local [:status :estimate :verdict])
                               :record (select-keys (:record local) [:smoothed]))
                step (link/step-up state message)
                next-state (:state step)
                choice (:action next-state)]
            (cond
              (not= :ok (:status step)) step
              (some? (:stop next-state)) (finish config start next-state after)
              (= :selected (:status choice))
              (let [[moved event] (world/act (:world after) (world/upper-actions (:action choice)))]
                (recur next-state (link/next-prior config next-state)
                       (-> after
                           (assoc :world moved)
                           (update :events conj (assoc event :level :upper :turn turn :step turn)))))
              (= :selected-tied (:status choice))
              {:status :indeterminate :reason :tied-actions :actions (:actions choice)}
              :else choice)))))))

(defn- play [config world upper-counts lower-counts reading stopped]
  (let [started (System/nanoTime)
        result (run-trials config world upper-counts lower-counts reading stopped)
        elapsed (/ (- (System/nanoTime) started) 1e6)]
    (if (= :ok (:status result))
      (-> result
          (assoc-in [:timings :round-ms] elapsed)
          (assoc-in [:timings :upper-ms] (- elapsed (reduce + (get-in result [:timings :lower-ms])))))
      (assoc (select-keys result [:status :reason :actions :index :turn :step :verdict
                                 :numbers :receipts :delta :n :level :kind :part :seam :field])
             :world world :events []))))

(defn run-round
  "Start a round from counts and a reading index, or continue a successful
  round with both stopped predecessors. Published counts are rounded for the
  next opening. Lower times include their seam checks and successor preparation."
  ([config world upper-counts lower-counts reading]
   (play config world upper-counts lower-counts reading {}))
  ([config {:keys [world counts next-reading stopped status]}]
   (if (and (= :ok status) (:upper stopped) (:lower stopped))
     (play config world (:upper counts) (:lower counts) next-reading stopped)
     {:status :refused :reason :missing-predecessor :world world :events []})))

(defn run-rounds
  "Return up to n rounds from seed, including the first refusal if one occurs."
  [config seed n]
  {:pre [(nat-int? n)]}
  (loop [results []]
    (if (or (= n (count results)) (and (seq results) (not= :ok (:status (peek results)))))
      results
      (recur (conj results
                   (if-let [previous (peek results)]
                     (run-round config previous)
                     (let [{:keys [upper lower]} (model/initial-counts config)]
                       (run-round config (world/start seed) upper lower 0))))))))
