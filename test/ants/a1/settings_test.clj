(ns ants.a1.settings-test
  (:require [ants.a1.check :as check]
            [ants.a1.feed :as feed]
            [ants.a1.model :as model]
            [ants.a1.settings :as alice]
            [ants.worker.settings :as settings]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.trial :as trial]))

(def config (model/default-configuration))

;; Independent paths in the two engine inputs, after common values are merged.
(def expected-fields
  {"stop" [[:lower :stop-test :bound]]
   "β.prior" [[:upper :beta-prior] [:lower :beta-prior]]
   "a.diagonal" (for [level [:upper :lower] i (range 4)] [level :counts :a i i])
   "c.upper.below-carrying" [[:upper :counts :c 3]]
   "c.lower.above-carrying" [[:lower :counts :c 1]]
   "d.upper.above-empty" [[:upper :counts :d 0]]
   "e.01" [[:upper :counts :e 1] [:lower :counts :e 1]]
   "η.e" [[:upper :rates :eta-e] [:lower :rates :eta-e]]})

(defn- inputs [cfg]
  {:upper (model/input cfg :upper) :lower (model/input cfg :lower)})

(deftest every-position-starts-both-trials
  (let [base (inputs config)
        entries (settings/describe alice/registry)]
    (is (= (set (keys expected-fields)) (set (map :key entries))))
    (is (= 8 (count entries)))
    (is (= 23 (reduce + (map (comp count :positions) entries))))
    (doseq [{:keys [key default positions]} entries]
      (is (apply < (map edn/read-string positions)))
      (is (some #{default} positions))
      (doseq [path (expected-fields key)]
        (is (= (edn/read-string default) (get-in base path))))
      (doseq [text positions]
        (testing (str key " " text)
          (let [value (edn/read-string text)
                result (alice/effective config [[key text]])
                actual (inputs (:config result))
                expected (reduce #(assoc-in %1 %2 value) base (expected-fields key))]
            (is (= :ok (:status result)))
            (is (= text (get-in result [:settings key])))
            (is (= (if (= default text) [] [{:key key :default default :actual text}])
                   (:changed result)))
            ;; The engine derives novelty from the modified likelihood counts.
            (is (= (update-vals expected #(dissoc % :novelty))
                   (update-vals actual #(dissoc % :novelty))))
            (doseq [input (vals actual)]
              (is (= :ok (:status (trial/begin input)))))))))))

(deftest defaults-and-description
  (let [entries (settings/describe alice/registry)
        result (alice/effective config [])]
    (is (= {:status :ok :config config :settings (into {} (map (juxt :key :default) entries))
            :changed []} result))
    (is (= entries (json/read-str (json/write-str entries) :key-fn keyword)))
    (is (every? #(or (string? %) (integer? %))
                (mapcat #(concat [(:key %) (:id %) (:label %) (:sentence %) (:default %)]
                                 (:positions %)) entries)))
    (is (= ["0/1" "1/16" "1/8" "3/16" "1/4"] (:positions (first entries))))
    (is (= (alice/effective config [["stop" "1/4"]]) (alice/effective config [["stop" "2/8"]])))
    (is (= {:status :refused :error "invalid-setting" :key "stop"
            :reason "value is outside the allowed positions"}
           (alice/effective config [["stop" "3/32"]])))))

(deftest stop-endpoints-bind-the-audit
  (doseq [[text stops store] [["0/1" [2 2 2] 1] ["1/4" [0 2 0] 0]]]
    (let [effective (:config (alice/effective config [["stop" text]]))
          opening (feed/start effective 24)
          run (feed/advance opening)
          result (:previous run)
          wrong (check/check-round config opening result)]
      (is (= "ok" (get-in run [:row "status"])))
      (is (= text (get-in run [:row "settings" "lower" "stop-bound"])))
      (is (= stops (mapv :stop (get-in result [:records :lower]))))
      (is (= store (get-in result [:world :store])))
      (is (= :valid (:status (check/check-round effective opening result))))
      (is (= :invalid (:status wrong)))
      (is (= :testBound (get-in wrong [:parts :records :reason]))))))
