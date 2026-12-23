(ns ants.v2.demo-test
  (:require [ants.v2.demo :as demo]
            [ants.v2.wire :as wire]
            [ants.v2.world :as world]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [futon2.aif.generic.model :as model]
            [futon2.aif.generic.trial :as trial])
  (:import [java.io PushbackReader StringReader StringWriter]))

(defn- wire-response [text]
  (let [output (StringWriter.)]
    (wire/serve! (StringReader. text) output)
    (str output)))

(def ^:private request "{:seed 42 :horizon 2}")
(def ^:private successful-output (delay (wire-response request)))
(def ^:private successful (delay (edn/read-string @successful-output)))

(deftest counted-horizon-delivers
  (let [{:keys [status delivered? trace record verdict] :as result} @successful]
    (is (= :ants.v2/a0-wire-v1 (:schema/id result)))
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
  (let [fresh (wire-response request)
        eof (Object.)]
    (is (= @successful-output fresh))
    (with-open [r (PushbackReader. (StringReader. fresh))]
      (is (map? (edn/read {:eof eof} r)))
      (is (identical? eof (edn/read {:eof eof} r))))))

(deftest delivered-state-actions-differ-in-the-model-and-world
  (let [food (:world (world/enact (world/start 42) :forage))
        delivered (:world (world/enact food :return))
        left (world/enact delivered :forage)
        stayed (world/enact delivered :return)
        b (:B (demo/bundled-model 3))]
    (is (= [0 1 0 0] (get-in b [0 3])))
    (is (= [0 0 0 1] (get-in b [1 3])))
    (is (= [:left-after-delivery :food false]
           ((juxt :effect (comp :tile :world) (comp :delivered? :world)) left)))
    (is (= [:kept-delivery :home true]
           ((juxt :effect (comp :tile :world) (comp :delivered? :world)) stayed)))))

(deftest numeric-text-round-trips-through-the-generic-shell
  (let [model (->> (demo/bundled-model 2)
                   (walk/postwalk (fn [x] (if (ratio? x) (str x) x))))
        model (-> model
                  (assoc :delta-beta "1/4096")
                  (assoc-in [:rates :omega-a] "0.9"))
        result (edn/read-string (wire-response (pr-str {:seed 42 :horizon 2 :model model})))]
    (is (= :ok (:status result)))
    (is (= "1/4096" (get-in result [:record :delta-beta])))
    (is (= "9/10" (get-in result [:record :omegaA])))
    (is (= {:lexeme "1/4096" :ratio "1/4096" :method :ratio-literal}
           (get-in result [:conversion-receipts [:delta-beta]])))
    (is (= {:lexeme "0.9" :ratio "9/10" :method :decimal-literal}
           (get-in result [:conversion-receipts [:rates :omega-a]])))
    (is (every? integer? (filter number? (tree-seq coll? seq result))))))

(deftest derives-delta-beta-from-decoded-prior
  (let [model (walk/postwalk #(if (ratio? %) (str %) %) (demo/bundled-model 1))
        result (wire/handle-request {:seed 42 :horizon 1 :model (assoc model :beta-prior "3/2")})]
    (is (not (contains? model :delta-beta)))
    (is (= :ok (:status result)))
    (is (= 3/8192 (get-in result [:record :delta-beta])))
    (is (not (contains? (:conversion-receipts result) [:delta-beta])))))

(deftest old-delta-beta-refused-in-model-and-wire
  (let [model (assoc (demo/bundled-model 1) :delta-beta 1/8)
        wire-model (walk/postwalk #(if (ratio? %) (str %) %) model)
        refused {:status :refused :stage :begin :reason :delta-beta-mismatch :trace []}]
    (doseq [result [(demo/run-trial 42 model)
                    (edn/read-string
                     (wire-response (pr-str {:seed 42 :horizon 1 :model wire-model})))]]
      (is (= refused (select-keys result (keys refused)))))))

(deftest float-input-never-reaches-the-engine
  (let [model (-> (walk/postwalk (fn [x] (if (ratio? x) (str x) x)) (demo/bundled-model 2))
                  (assoc-in [:B 0 0 1] 0.125))]
    (with-redefs [demo/run-trial (fn [_ _] (throw (ex-info "Float reached core" {})))]
      (is (= {:schema/id :ants.v2/a0-wire-v1 :status :refused :stage :request
              :reason :expected-integer-or-number-string :path [:B 0 0 1]}
             (edn/read-string (wire-response (pr-str {:seed 42 :horizon 2 :model model}))))))))

(deftest protocol-does-not-admit-a-second-form
  (let [result (edn/read-string (wire-response (str request " {}")))]
    (is (= :extra-form (:reason result)))))

(deftest horizon-three-finishes-after-delivery
  (let [{:keys [trace verdict status delivered? record]} (demo/run-demo 42 3)]
    (is (= :ok status))
    (is (= :valid (:run verdict) (get-in verdict [:counts :QCountsValid])))
    (is (true? delivered?))
    (is (= 3 (:stop record)))
    (is (= [0 1 1 nil] (mapv :enacted-index trace)))
    (is (= [:picked-up :delivered-food :kept-delivery nil] (mapv :effect trace)))))
