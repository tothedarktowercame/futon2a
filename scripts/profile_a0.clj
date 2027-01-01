(require '[ants.v2.demo :as demo]
         '[futon2.aif.generic.trial :as trial]
         '[futon2.aif.generic.model :as model])

;; Repeat the 4-state ant with an independent, persistent hidden tag.
;; The tag is uniform, unobserved, and cannot change any cue or decision.
;; The 4-state run is the exact marginal control for the hidden tag.
;; clojure -J-XX:ActiveProcessorCount=2 -Sdeps '{:aliases {:profile-a0 {:main-opts ["scripts/profile_a0.clj"]}}}' -M:v2-dev:profile-a0
(defn input [s u h]
  (let [m (demo/bundled-model h)
        copies (quot s 4)
        padded (fn [i row]
                 (vec (concat (repeat (* 4 i) 0) row
                              (repeat (- s (* 4 (inc i))) 0))))
        blocks (fn [b] (vec (for [i (range copies) row b] (padded i row))))
        wait (mapv #(assoc (vec (repeat s 0)) % 1) (range s))
        reset (vec (for [i (range copies) _ (range 4)] (padded i [1 0 0 0])))]
    (-> m
        (assoc :states (vec (range s)) :actions (subvec [:forage :return :wait :reset] 0 u)
               :B (subvec (conj (mapv blocks (:B m)) wait reset) 0 u)
               :delta-beta 1/4096)
        (update-in [:counts :a] #(vec (mapcat identity (repeat copies %))))
        (update-in [:counts :d] #(vec (mapcat identity (repeat copies %))))
        (assoc-in [:counts :e] (vec (repeat (count (model/enumerate-policies (vec (range u)) h)) 1))))))

(defn bits [record]
  (reduce (fn [[n d] x]
            (if (ratio? x)
              [(max n (.bitLength (biginteger (numerator x))))
               (max d (.bitLength (biginteger (denominator x))))]
              [n d]))
          [0 0] (tree-seq coll? seq record)))

(defn classify [stack]
  (let [names (map #(.getClassName ^StackTraceElement %) stack)
        has? (fn [p] (some #(re-find p %) names))]
    (cond-> [(cond (has? #"generic\.(transcendental|logcert)\$") :logs
                   (has? #"model\$enumerate_policies") :enumerate
                   (has? #"generic\.belief\$") :belief
                   (has? #"generic\.(run_record|rollout_record|precise_record|record_values)\$") :record
                   :else :other)]
      (has? #"java.math.(BigInteger|MutableBigInteger|BigDecimal)|clojure.lang.(Ratio|Numbers\$RatioOps|BigInt)") (conj :arithmetic)
      (has? #"generic\.(run_record|rollout_record|precise_record|record_values)\$") (conj :record-inclusive))))

(defn local-input []
  ;; Conditions are [carrying? terrain], terrain order nest food trace open.
  ;; One action per trial. Pickup and deposit depend on the source terrain.
  (let [terrain (fn [action i]
                  (case action
                    :forage [1/16 3/4 1/16 1/8]
                    :return [3/4 1/16 1/16 1/8]
                    :pheromone [0 0 1 0]
                    :hold (assoc [0 0 0 0] i 1)))
        actions [:hold :forage :return :pheromone]
        row (fn [action j]
              (let [t (mod j 4)
                    loaded? (>= j 4)
                    cargo? (cond
                             (and (= action :forage) (= t 1)) true
                             (and (= action :return) (= t 0)) false
                             :else loaded?)
                    next (terrain action t)]
                (if cargo? (into [0 0 0 0] next) (into next [0 0 0 0]))))]
    (-> (demo/bundled-model 1)
        (assoc :states (vec (range 8)) :observations (vec (range 8))
               :actions actions :delta-beta 1/4096
               :B (mapv (fn [a] (mapv #(row a %) (range 8))) actions))
        (assoc :counts {:a (mapv #(assoc (vec (repeat 8 1)) % 17) (range 8))
                        :c [20 12 3 1 18 10 3 1] :d [1 1 1 1 1 1 1 1]
                        :e [1 4 3 1]}))))

(defn profile [s u h sampling? local? & [cues]]
  (let [m (if local? (local-input) (input s u h))
        target (Thread/currentThread)
        phase (atom nil)
        samples (atom {})
        sampler (Thread. (fn []
                           (while (not= :done @phase)
                             (let [p @phase]
                               (when p
                                 (let [stack (.getStackTrace target)]
                                   (when (and (= p @phase) (seq stack))
                                     (swap! samples update-in [p :n] (fnil inc 0))
                                     (doseq [k (classify stack)]
                                       (swap! samples update-in [p k] (fnil inc 0))))))
                             (Thread/sleep 5)))))
        times (atom {})
        timed (fn [p f]
                (reset! phase p)
                (let [t (System/nanoTime) result (f)]
                  (swap! times update p (fnil + 0) (/ (- (System/nanoTime) t) 1e6))
                  (reset! phase nil)
                  result))]
    (when sampling? (.start sampler))
    (try
      (let [initial (timed :begin #(trial/begin m))
            states (reduce (fn [state o]
                             (let [r (timed :step #(trial/step 8 state (model/received :said o)))]
                               (when-not (= :ok (:status r))
                                 (throw (ex-info "step" (select-keys r [:status :reason]))))
                               (:state r)))
                           initial (take (inc h) (or cues [0 2 3 3 3])))
            result (timed :finish #(trial/finish states))
            record (:record result)]
        (prn {:local? local? :cues cues :size [s u h] :ms @times :samples @samples :bits (bits record)
              :actions (mapv :action (:step record))
              :verdict [(:run (:verdict result)) (get-in result [:verdict :counts :QCountsValid])]
              :status (select-keys result [:status :reason])})
        record)
      (finally (reset! phase :done) (when sampling? (.join sampler))))))

(profile 4 2 2 false false)
(let [base (profile 4 2 2 true false)]
  (doseq [s [8 16 32]]
    (let [joint (profile s 2 2 true false)]
      (prn {:projection s
            :same-actions (= (mapv :action (:step base)) (mapv :action (:step joint)))
            :same-belief (= (mapv :belief (:step base))
                            (mapv (fn [st]
                                    (mapv (fn [b] (apply mapv + (partition 4 b)))
                                          (:belief st))) (:step joint)))
            :same-points (into {} (for [k [:G :beta :posterior]]
                                     [k (= (mapv k (:step base)) (mapv k (:step joint)))]))
            :max-point-difference
            (into {} (for [k [:G :beta :posterior]]
                       [k (reduce max (map (fn [x y] (double (abs (- x y))))
                                           (flatten (map k (:step base)))
                                           (flatten (map k (:step joint)))))]))}))))
(doseq [[s u h] [[4 3 2] [4 4 2] [4 2 3] [4 2 4] [4 2 2] [4 2 1]]]
  (profile s u h true false))
(doseq [cues [[0 1] [1 5] [5 4] [4 0] [0 1] [1 5] [5 4] [4 0]]]
  (profile 8 4 1 true true cues))
