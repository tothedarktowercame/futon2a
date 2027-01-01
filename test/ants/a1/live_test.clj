(ns ants.a1.live-test
  (:require [ants.a1.feed :as feed]
            [ants.a1.live :as live]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(defn- read-feed [live query]
  (let [[status body] (live/response live query)]
    (is (= 200 status))
    (json/read-str body)))

(defn- finish! [live]
  (when-let [thread @(:producer live)]
    (.join ^Thread thread 30000)
    (is (not (.isAlive ^Thread thread)))))

(deftest a-watched-run-publishes-the-real-first-round
  (let [live (live/create 1)
        advance feed/advance
        gate (CountDownLatch. 1)]
    (is (nil? @(:producer live)))
    (is (nil? @(:current live)))
    (with-redefs [feed/advance (fn [run] (.await gate) (advance run))]
      (try
        (let [opening (read-feed live nil)]
          (is (= 24 (get opening "seed")))
          (is (= "running" (get opening "state")))
          (is (= [] (get opening "rounds")))
          (is (= opening (read-feed live "seed=24&from=0"))))
        (finally (.countDown gate)))
      (finish! live))
    (let [page (read-feed live nil)
          row (first (get page "rounds"))
          steps (get row "steps")]
      (is (= "complete" (get page "state")))
      (is (= "ok" (get row "status")))
      (is (= "valid" (get-in row ["check" "status"])))
      (is (= (get row "engine") (get page "engine")))
      (is (= ["work" "forage" "inspect" "tend"] (keep #(get-in % ["variables" "u"]) steps)))
      (is (= [1 1 0] (for [step steps :when (get-in step ["variables" "stop" "stopped"])]
                       (get step "t"))))
      (is (= [] (get (read-feed live "from=1") "rounds")))
      (is (= page (read-feed live "from=0"))))))

(deftest replacing-a-seed-retires-its-work-before-the-next-advance
  (let [live (live/create 2)
        calls (atom [])
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)]
    (with-redefs [feed/advance (fn [run]
                                (let [seed (get-in run [:world :seed])
                                      n (inc (:round run))]
                                  (swap! calls conj [seed n (Thread/currentThread)])
                                  (when (= seed 24)
                                    (.countDown entered)
                                    (.await release))
                                  (assoc run :round n :row {"seed" seed "round" n "status" "ok"})))]
      (try
        (read-feed live "seed=24")
        (is (.await entered 5 TimeUnit/SECONDS))
        (let [replacement (read-feed live "seed=7")]
          (is (= 7 (get replacement "seed")))
          (is (= [] (get replacement "rounds")))
          (is (= 1 (count @calls))))
        (finally (.countDown release)))
      (finish! live))
    (is (= [[24 1] [7 1] [7 2]] (mapv #(subvec % 0 2) @calls)))
    (is (= 1 (count (set (map last @calls)))))
    (let [rows (get (read-feed live nil) "rounds")]
      (is (= [7 7] (mapv #(get % "seed") rows)))
      (is (= [(second rows)] (get (read-feed live "from=1") "rounds")))
      (is (= [] (get (read-feed live "from=9223372036854775807") "rounds"))))))

(deftest failed-rows-end-the-run
  (doseq [status ["invalid" "refused" "indeterminate"]]
    (let [live (live/create 2)
          calls (atom 0)
          failed {"round" 1 "status" status "reason" "planted" "steps" []}]
      (with-redefs [feed/advance (fn [run] (swap! calls inc) (assoc run :row failed))]
        (read-feed live nil)
        (finish! live)
        (let [page (read-feed live "seed=24")]
          (is (= "stopped" (get page "state")))
          (is (= "planted" (get page "reason")))
          (is (= [failed] (get page "rounds")))
          (is (= 1 @calls)))))))

(deftest producer-keeps-the-exception-message
  (let [live (live/create 1)]
    (with-redefs [feed/advance (fn [_] (throw (ex-info "bad trial input" {})))]
      (read-feed live nil)
      (finish! live)
      (let [page (read-feed live nil)]
        (is (= "stopped" (get page "state")))
        (is (= "bad trial input" (get page "reason")))
        (is (= [] (get page "rounds")))))))

(deftest invalid-queries-do-not-start-a-run
  (let [live (live/create)]
    (doseq [query ["" "seed=" "seed=-1" "seed=10000" "seed=24&seed=2" "seed=9.9"
                   "seed=abc" "seed=9223372036854775808" "from=-1" "from=2&from=1"
                   "from=9223372036854775808" "seed=24&other=1"]]
      (is (= 400 (first (live/response live query)))))
    (is (nil? @(:producer live)))
    (is (nil? @(:current live)))))
