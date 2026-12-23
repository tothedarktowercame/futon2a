(ns ants.v2.demo-test
  (:require [ants.v2.demo :as demo]
            [ants.v2.main :as main]
            [ants.v2.world :as world]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.model :as model]
            [futon2.aif.generic.trial :as trial]))

(def ^:private successful-output (delay (with-out-str (main/-main "42" "2"))))
(def ^:private successful (delay (edn/read-string @successful-output)))

(deftest counted-horizon-delivers
  (let [{:keys [status delivered? trace record verdict] :as result} @successful]
    (is (= :ants.v2/a0-trial-v1 (:schema/id result)))
    (is (= :ok status))
    (is (true? delivered?))
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (= 2 (:stop record)))
    (is (= [0 2 3] (mapv :observation trace)))
    (is (= [0 1 nil] (mapv :enacted-index trace) (mapv :action (:step record))))
    (is (= [:picked-up :delivered-food nil] (mapv :effect trace)))
    (is (= [:selected :selected :none] (mapv (comp :status :engine-choice) trace)))
    (is (= {:status :ok} (demo/check-completion 2 result trace)))
    (is (not= (:dBefore record) (:dAfter record)))))

(deftest trace-tamper-refuses
  (let [{:keys [trace] :as result} @successful]
    (is (= {:status :refused :reason :trace-action-mismatch}
           (demo/check-completion 2 result (assoc-in trace [0 :enacted-index] 1))))
    (is (= {:status :refused :reason :trace-observation-mismatch}
           (demo/check-completion 2 result (assoc-in trace [1 :observation] 1))))))

(deftest invalid-model-refuses-before-world-start
  (with-redefs [world/start (fn [_] (throw (ex-info "Invalid model reached world" {})))]
    (let [bad (assoc-in (demo/bundled-model 2) [:B 0 0 2] 3/4)
          result (demo/run-trial 42 bad)]
      (is (= :refused (:status result)))
      (is (= :begin (:stage result)))
      (is (= :invalid-b (:reason result)))
      (is (empty? (:trace result))))))

(deftest no-fallback-when-step-phase-or-nested-action-refuses
  (let [selected {:status :selected :action 0}
        active {:phase :active :action selected}]
    (doseq [[reply reason stage]
            [[{:status :refused :reason :failed-step :state active} :failed-step :step]
             [{:status :ok :state (assoc active :phase :stopped-by-test)} :unexpected-phase :step]
             [{:status :ok :state (assoc active :action {:status :indeterminate :reason :overlap})}
              :overlap :action]
             [{:status :ok :state (assoc active :action {:status :refused :reason :no-masses})}
              :no-masses :action]]]
      (with-redefs [trial/step (fn [_ _ _] reply)
                    world/enact (fn [_ _] (throw (ex-info "Refusal reached world action" {})))
                    trial/finish (fn [_] (throw (ex-info "Incomplete trial finished" {})))]
        (let [result (demo/run-demo 42 2)]
          (is (#{:refused :indeterminate} (:status result)))
          (is (= stage (:stage result)))
          (is (= reason (:reason result)))
          (is (= [nil] (mapv :enacted-index (:trace result)))))))))

(deftest first-tied-index-controls-world-and-next-observation
  (letfn [(run-tie [indices]
            (let [seen (atom [])]
              (with-redefs [trial/step
                            (fn [_ state receipt]
                              (swap! seen conj receipt)
                              (if (zero? (:t state))
                                {:status :ok
                                 :state (assoc state :t 1 :action {:status :selected-tied :actions indices})}
                                {:status :indeterminate :reason :fixture-end :state state}))]
                (demo/run-demo 42 2))
              @seen))]
    (testing "forage then cargo cue, versus return then home cue"
      (is (= [(model/received :said 0) (model/received :said 2)] (run-tie [0 1])))
      (is (= [(model/received :said 0) (model/received :said 0)] (run-tie [1 0]))))))

(deftest cli-writes-one-map-and-is-repeatable
  (let [fresh (with-out-str (main/-main))
        eof (Object.)]
    (is (= @successful-output fresh))
    (with-open [r (java.io.PushbackReader. (java.io.StringReader. fresh))]
      (is (map? (edn/read {:eof eof} r)))
      (is (identical? eof (edn/read {:eof eof} r))))))
