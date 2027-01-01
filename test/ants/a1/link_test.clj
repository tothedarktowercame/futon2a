(ns ants.a1.link-test
  (:require [ants.a1.link :as link]
            [ants.a1.lower :as lower]
            [ants.a1.model :as model]
            [ants.a1.world :as world]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.model :as generic]
            [futon2.aif.generic.rollout-record :as rollout]
            [futon2.aif.generic.trial :as trial]))

(def config (model/default-configuration))

(def upper (:upper (model/initial-counts config)))

(defn- step [state cue]
  (let [result (trial/step 8 state (generic/received :said cue))]
    (is (= :ok (:status result)))
    (:state result)))

(defn- upper-run [counts]
  (let [initial (trial/begin (model/input config :upper counts))
        first-turn (step initial 0)
        second-turn (step first-turn 1)
        priors [(link/first-prior config counts)
                (link/next-prior config first-turn)
                (link/next-prior config second-turn)]
        {:keys [record verdict]} (trial/finish (step second-turn 3))]
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= {:status :ok} (link/check-handoffs priors record)))
    (is (= priors [(get-in record [:step 0 :handedFirst])
                   (get-in record [:step 0 :handedDown])
                   (get-in record [:step 1 :handedDown])]))
    (doseq [prior priors]
      (is (= 1 (reduce + prior)))
      (is (every? #(or (integer? %) (ratio? %)) prior)))
    {:turn first-turn :priors priors :record record}))

(deftest opening-prediction-from-the-counts
  (let [a (get-in config [:common :counts :a])
        d (get-in config [:upper :counts :d])
        expected (mapv (fn [column]
                         (reduce + (map (fn [weight row]
                                          (* (/ weight (reduce + d))
                                             (/ (row column) (reduce + row))))
                                        d a)))
                       (range 4))
        prior (link/first-prior config upper)]
    (is (= [36/88 15/88 22/88 15/88] expected prior))
    (is (= 1 (reduce + prior)))
    (is (not= prior (link/first-prior config (assoc upper :d [1 1 1 1]))))))

(deftest weighted-prediction-uses-both-supported-policies
  (let [{:keys [turn priors record]} (upper-run (assoc upper :e [3 0 1 0]))
        [p z1 q z2] (get-in record [:step 0 :posterior])
        ;; Cue 0 gives the filtered proportions [32 1 2 1]/36.
        ;; Under either action the empty share is (32/4 + 2 + 3/4)/36.
        empty (/ (+ 32/4 2 3/4) 36)
        loaded (- 1 empty)
        mixed [(* p empty) (* p loaded) (* q empty) (* q loaded)]
        ;; A has a matching weight of 8 and three other weights of 1.
        expected (mapv #(/ (+ 1 (* 7 %)) 11) mixed)
        assemble rollout/assemble-step]
    (is (and (pos? p) (pos? q) (zero? z1) (zero? z2)))
    (is (= mixed (get-in record [:step 0 :predictedNext])))
    (is (= expected (second priors)))
    (is (= 0 (get-in record [:step 0 :action])))
    (testing "changing only the selected label on the assembled step"
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (assoc (apply assemble args) :action 1))]
        (is (= expected (link/next-prior config turn)))))
    (testing "altering the policy weights changes the actual posterior and forecast"
      (let [other (upper-run (assoc upper :e [1 0 3 0]))]
        (is (not= (get-in record [:step 0 :posterior])
                  (get-in other [:record :step 0 :posterior])))
        (is (not= expected (second (:priors other))))))))

(deftest checked-handoffs-start-lower-trials-and-reject-mismatches
  (let [{:keys [priors record turn]} (upper-run upper)
        counts (:lower (model/initial-counts config))]
    (doseq [prior (take 2 priors)]
      (let [result (lower/run config (world/start 42) counts prior 0)]
        (is (= :ok (:status result)))
        (is (= :valid (get-in result [:verdict :run])
               (get-in result [:verdict :counts :QCountsValid])))
        (is (= prior (get-in result [:record :dHanded]) (get-in result [:record :step 0 :D])))
        (is (= (:d counts) (get-in result [:record :dBefore])))
        (is (= (mapv + (mapv #(* 255/256 %) (:d counts)) (:estimate result))
               (get-in result [:counts :d])))
        (is (not= (:d counts) (get-in result [:counts :d])))))
    (is (= {:status :refused :reason :inconsistent-handoff :index 1}
           (link/check-handoffs (assoc priors 1 (first priors)) record)))
    (is (= {:status :refused :reason :missing-handoff :index 2}
           (link/check-handoffs priors (update-in record [:step 1] dissoc :handedDown))))
    (is (= :missing-handoff (:reason (link/check-handoffs (pop priors) record))))
    (let [assemble rollout/assemble-step]
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (assoc (apply assemble args) :handedFirst [1 0 0 0]))]
        (is (= {:status :refused :reason :inconsistent-handoff :index 0}
               (link/next-prior config turn))))
      (with-redefs [rollout/assemble-step (fn [& args]
                                            (dissoc (apply assemble args) :handedDown))]
        (is (= {:status :refused :reason :missing-handoff :index 1}
               (link/next-prior config turn)))))))

(def lower-counts (:lower (model/initial-counts config)))

(defn- soft-run []
  ;; Isolated lower runs provide test messages. No upper action is enacted.
  (loop [state (trial/begin (model/input config :upper))
         priors [(link/first-prior config upper)]
         runs []
         seeds [42 0 24]]
    (let [local (lower/run config (world/start (first seeds)) lower-counts (peek priors) 0)
          result (link/step-up state local)
          next-state (:state result)
          runs (conj runs local)]
      (is (= :ok (:status local) (:status result)))
      (if (next seeds)
        (recur next-state (conj priors (link/next-prior config next-state)) runs (next seeds))
        {:upper (link/finish-upper next-state) :priors priors :runs runs}))))

(deftest mixed-estimates-are-certified-and-learned
  (let [{:keys [upper priors runs]} (soft-run)
        {:keys [record verdict]} upper
        receipts (:rcv record)
        first-receipt (first receipts)
        x (get-in runs [0 :record :smoothed 0])
        kernel (get-in record [:step 0 :A])]
    (is (= :ok (:status upper)))
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= verdict (trial/check-record record)))
    (is (= {:status :ok} (link/check-handoffs priors record)))
    (is (every? #(< 0 % 1) x))
    (is (= 1 (reduce + x)))
    (is (= kernel (:K first-receipt)))
    (doseq [[local receipt] (map vector runs receipts)]
      (is (= :soft (:kind receipt)))
      (is (= (:estimate local) (:xi receipt) (:l receipt)))
      (is (= {:status :ok} (link/check-upward (:record local) receipt)))
      (is (some? (:logK receipt))))
    ;; Independent floating-point comparison, absolute tolerance 10^-7.
    (doseq [[row value] (map vector kernel (:likelihood first-receipt))]
      (let [expected (Math/exp (reduce + (map #(* (double %1) (Math/log (double %2))) x row)))
            arithmetic (reduce + (map * x row))]
        (is (ratio? value))
        (is (< (abs (- expected (double value))) 1e-7))
        (is (> (- (double arithmetic) (double value)) 1e-7))))
    (let [before (get-in record [:wholeCounts :cBefore])
          expected (mapv + (mapv #(* 255/256 %) before)
                         (mapv #(* 1/16 %) (apply mapv + (map :estimate runs))))]
      (is (= expected (get-in record [:wholeCounts :cAfter]))))
    (doseq [[field reason] [[:xi :xi-mismatch] [:l :learning-vector-mismatch]]]
      (is (= {:status :refused :reason reason}
             (link/check-upward (:record (first runs)) (update-in first-receipt [field 0] inc)))))))

(deftest a-point-reads-the-exact-column
  (let [start (trial/begin (model/input config :upper))
        local (lower/run config (world/start 42) lower-counts [1 0 0 0] 0)
        soft (link/step-up start local)
        hard (trial/step 8 start (generic/received :said 0))
        receipt (:received soft)
        terminal (-> (:state soft) (step 1) (step 3))
        checked (link/finish-upper terminal)]
    (is (= :ok (:status soft) (:status hard) (:status checked)))
    (is (= [1 0 0 0] (:xi receipt) (:l receipt)))
    (is (= (mapv first (get-in start [:model :A])) (:likelihood receipt)))
    (is (= (get-in hard [:state :beliefs]) (get-in soft [:state :beliefs])))
    (is (= :valid (get-in checked [:verdict :run]) (get-in checked [:verdict :counts :QCountsValid])))
    (is (= {:status :ok} (link/check-upward (:record local) (get-in checked [:record :rcv 0]))))
    (is (= :unchecked-lower-run (:reason (link/step-up start (assoc local :status :refused)))))
    (is (= :estimate-mismatch (:reason (link/step-up start (assoc local :estimate [0 1 0 0])))))))

(deftest zero-kernel-entries-are-read-only-at-positive-weight
  (let [start (trial/begin (model/input config :upper))
        sparse (assoc-in start [:model :A 0] [1 0 0 0])
        point (lower/run config (world/start 42) lower-counts [1 0 0 0] 0)
        mixed (lower/run config (world/start 42) lower-counts (link/first-prior config upper) 0)]
    (is (= 1 (get-in (link/soft-receipt sparse point) [:likelihood 0])))
    (is (= 0 (get-in (link/soft-receipt sparse mixed) [:likelihood 0])))))

(deftest an-uncertifiable-likelihood-is-refused-with-its-inputs
  (let [initial (trial/begin (model/input config :upper))
        local (lower/run config (world/start 42) lower-counts (link/first-prior config upper) 0)
        altered (assoc-in (link/soft-receipt initial local) [:likelihood 0] 1)
        first-step (trial/step 8 initial altered)
        terminal (-> (:state first-step) (step 1) (step 3))
        refused (link/finish-upper terminal)]
    (is (= :refused (:status refused)))
    (is (= :soft-likelihood-log (:reason refused)))
    (is (= altered (dissoc (first (:receipts refused)) :logK)))
    (is (nil? (:record refused)))))

(deftest asymmetric-likelihood-reads-one-state-row-at-a-time
  (let [counts (assoc-in upper [:a 0 1] 5)
        initial (trial/begin (model/input config :upper counts))
        local (lower/run config (world/start 42) lower-counts (link/first-prior config counts) 0)
        x (:estimate local)
        result (link/step-up initial local)
        terminal (-> (:state result) (step 1) (step 3))
        {:keys [record verdict status]} (link/finish-upper terminal)
        likelihood (get-in record [:rcv 0 :likelihood])
        ;; Row zero has mass [8 5 1 1]/15. Each other row has one 8
        ;; and three ones, with total 11. These products use the counts directly.
        [x0 x1 x2 x3] (mapv double x)
        expected [(/ (* (Math/pow 8 x0) (Math/pow 5 x1)) 15)
                  (/ (Math/pow 8 x1) 11)
                  (/ (Math/pow 8 x2) 11)
                  (/ (Math/pow 8 x3) 11)]]
    (is (every? #(< 0 % 1) x))
    (is (= :ok status (:status result)))
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= verdict (trial/check-record record)))
    (is (= 4 (count likelihood)))
    (doseq [[want got] (map vector expected likelihood)]
      (is (< (abs (- want (double got))) 1e-7)))))
