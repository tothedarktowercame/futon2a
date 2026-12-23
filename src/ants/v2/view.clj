(ns ants.v2.view
  "JSONL viewer for the bundled ants v2 demo and its seed/action replays."
  (:require [ants.v2.world :as world]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [java.io IOException PushbackReader Writer]))

(def ^:private run-schema :ants.v2/run-v1)
(def ^:private run-keys #{:schema/id :seed :horizon :actions :observations})

(defn- valid-horizon? [h]
  (and (int? h) (<= 1 h 4)))

(defn- labels [xs] (mapv name xs))

(defn- start-event [seed horizon]
  (array-map :event "start" :world "ants/v2" :seed seed :horizon horizon
             :actions (labels world/action-order)
             :observations (labels world/observation-order)))

(defn- frame-event [{:keys [t tile cargo? delivered?]}]
  (array-map :event "frame" :t t :tiles ["home" "food"]
             :ant (name tile) :cargo cargo? :delivered delivered?))

(defn- step-event [t observation selected effect elapsed-ms]
  (cond-> (array-map :event "step" :t t
                     :observation (name (get world/observation-order observation))
                     :selected (some-> selected name) :elapsed_ms elapsed-ms)
    effect (assoc :effect (name effect))))

(defn- exact? [x] (or (integer? x) (ratio? x)))

(defn- point [a b]
  (when (and (exact? a) (= a b)) a))

(defn- rational-string [x]
  (if (ratio? x) (str x) (str x "/1")))

(defn- point-fields [event state]
  ;; The viewer rows are actions, not policies. The engine indexes these
  ;; masses in model action order; demo validates it against world/action-order.
  (let [[lo hi] (get-in state [:precision :beta-bracket])
        beta (point lo hi)
        masses (get-in state [:action :masses])
        posterior (when (and (vector? masses) (= (count world/action-order) (count masses)))
                    (mapv (fn [{:keys [lo hi]}] (point lo hi)) masses))]
    (cond-> event
      beta (assoc :beta (rational-string beta))
      (and posterior (every? some? posterior))
      (assoc :posterior (mapv rational-string posterior)))))

(defn- error-event [status stage reason]
  (array-map :event "error" :status (name status) :stage (name stage) :reason (name reason)))

(defn- end-event [verdicts path]
  (array-map :event "end" :status "ok" :verdicts verdicts :run_file path))

(defn- saved-run [seed horizon trace]
  {:schema/id run-schema :seed seed :horizon horizon
   :actions (mapv #(get world/action-order (:enacted-index %)) (pop trace))
   :observations (mapv :observation trace)})

(defn- write-run! [path run]
  (try
    (binding [*print-length* nil *print-level* nil]
      (spit path (str (pr-str run) "\n") :encoding "UTF-8"))
    true
    (catch IOException _ false)))

(defn live!
  "Emit the running demo's in-memory frames. Only a checked completion can
  produce a run file; it never contains frames, engine state, or a record."
  [emit! seed horizon path]
  (if-not (and (int? seed) (valid-horizon? horizon))
    (emit! (error-event :refused :request :invalid-seed-or-horizon))
    (do
      (emit! (start-event seed horizon))
      ;; Load the engine only for live mode; replay needs just the world.
      (let [run-demo (requiring-resolve 'ants.v2.demo/run-demo)
            on-step (fn [{:keys [t observation enacted-index effect world-after state elapsed-ms]}]
                      (emit! (point-fields
                              (step-event t observation (get world/action-order enacted-index)
                                          effect elapsed-ms)
                              state))
                      (when (some? enacted-index) (emit! (frame-event world-after))))
            {:keys [status stage reason trace verdict]}
            (run-demo seed horizon {:on-start #(emit! (frame-event %)) :on-step on-step})]
        (cond
          (not= :ok status)
          (emit! (error-event status (or stage :finish) reason))

          (and path (not (write-run! path (saved-run seed horizon trace))))
          (emit! (error-event :refused :save :run-file-write-failed))

          :else
          (emit! (end-event {:run (name (:run verdict))
                             :QCountsValid (name (get-in verdict [:counts :QCountsValid]))}
                            path)))))))

(defn- read-run [path]
  (try
    (with-open [reader (PushbackReader. (io/reader path :encoding "UTF-8"))]
      (let [eof (Object.)
            run (edn/read {:eof eof} reader)]
        (when (identical? eof (edn/read {:eof eof} reader)) run)))
    (catch IOException _ nil)
    (catch RuntimeException _ nil)))

(defn- valid-run? [run]
  (when (map? run)
    (let [{:keys [schema/id seed horizon actions observations]} run]
      (and (= run-keys (set (keys run))) (= run-schema id)
           (int? seed) (valid-horizon? horizon)
           (vector? actions) (= horizon (count actions))
           (every? (set world/action-order) actions)
           (vector? observations) (= (inc horizon) (count observations))
           (every? #(and (int? %) (<= 0 %) (< % (count world/observation-order))) observations)))))

(defn replay!
  "Check each observation before enacting the corresponding recorded action.
  Replay does not validate or reconstruct any engine verdict."
  [emit! path]
  (let [run (read-run path)]
    (if-not (valid-run? run)
      (emit! (error-event :refused :replay :invalid-run-file))
      (let [{:keys [seed horizon actions observations]} run]
        (emit! (start-event seed horizon))
        (loop [environment (world/start seed) t 0]
          (emit! (frame-event environment))
          (let [started (System/nanoTime)
                observed (world/observe environment)]
            (if (not= observed (get observations t))
              (emit! (assoc (error-event :refused :replay :observation-mismatch) :t t))
              (let [selected (get actions t)
                    {:keys [world effect]} (when selected (world/enact environment selected))
                    elapsed-ms (quot (- (System/nanoTime) started) 1000000)]
                (emit! (step-event t observed selected effect elapsed-ms))
                (if selected
                  (recur world (inc t))
                  (emit! (end-event {} path)))))))))))

(defn- emit-json! [^Writer output event]
  (.write output (json/write-str event))
  (.write output "\n")
  (.flush output))

(defn -main [& [mode arg1 arg2 arg3 & more :as args]]
  (let [output (io/writer System/out :encoding "UTF-8")
        emit! #(emit-json! output %)]
    (cond
      (and (= "live" mode) (<= 3 (count args) 4) (empty? more))
      (live! emit! (parse-long arg1) (parse-long arg2) arg3)

      (and (= "replay" mode) (= 2 (count args)))
      (replay! emit! arg1)

      :else
      (emit! (error-event :refused :request :invalid-arguments)))))
