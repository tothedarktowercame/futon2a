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
          (is (string? (get opening "run")))
          (is (= [] (get opening "changed")))
          (is (= "1/8" (get-in opening ["settings" "stop"])))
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

(deftest changed-bound-goes-through-the-real-producer-and-audit
  (let [live (live/create 1)
        opening (read-feed live "seed=24&stop=1%2F4")]
    (is (= [{"key" "stop" "default" "1/8" "actual" "1/4"}] (get opening "changed")))
    (is (= "1/4" (get-in opening ["settings" "stop"])))
    (is (= 8 (count (get opening "settings"))))
    (finish! live)
    (let [page (read-feed live nil)
          row (first (get page "rounds"))
          steps (get row "steps")]
      (is (= "complete" (get page "state")))
      (is (= "valid" (get-in row ["check" "status"])))
      (is (= "1/4" (get-in row ["settings" "lower" "stop-bound"])))
      (is (= ["forage" "work" "work" "tend"] (mapv #(get % "action") (get row "events"))))
      (is (= 0 (get-in row ["after" "store"])))
      (is (= [0 2 0] (for [step steps :when (get-in step ["variables" "stop" "stopped"])]
                       (get step "t"))))
      (is (= page (read-feed live "seed=24&stop=2%2F8")))
      (is (= [] (get (read-feed live "from=1") "rounds")))
      (is (= (get opening "run") (get page "run"))))))

(deftest changing-settings-discards-in-flight-work-and-resets-stale-polls
  (let [live (live/create 2)
        calls (atom [])
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)]
    (with-redefs [feed/advance (fn [run]
                                (let [bound (get-in run [:config :lower :stop-test :bound])
                                      n (inc (:round run))]
                                  (swap! calls conj [bound n (Thread/currentThread)])
                                  (when (= 1/8 bound)
                                    (.countDown entered)
                                    (.await release))
                                  (assoc run :round n :row {"round" n "status" "ok"
                                                            "bound" (str bound)})))]
      (let [old (read-feed live nil)
            id (get old "run")
            replacement (try
                          (is (.await entered 5 TimeUnit/SECONDS))
                          (let [new (read-feed live "seed=24&stop=0%2F1")]
                            (is (not= id (get new "run")))
                            (is (= [] (get new "rounds")))
                            (is (= 1 (count @calls)))
                            new)
                          (finally (.countDown release)))]
        (finish! live)
        (is (= [[1/8 1] [0 1] [0 2]] (mapv #(subvec % 0 2) @calls)))
        (is (= 1 (count (set (map last @calls)))))
        (let [page (read-feed live (str "run=" id "&from=99"))
              current (get replacement "run")]
          (is (= current (get page "run")))
          (is (= ["0" "0"] (mapv #(get % "bound") (get page "rounds"))))
          (is (= page (read-feed live nil)))
          (is (= [(second (get page "rounds"))]
                 (get (read-feed live (str "run=" current "&from=1")) "rounds")))
          (let [restored (read-feed live "seed=24")]
            (is (= [] (get restored "changed")))
            (is (= "1/8" (get-in restored ["settings" "stop"])))
            (is (not (contains? #{id current} (get restored "run"))))
            (finish! live)))))))

(deftest bad-settings-leave-the-held-run-and-producer-alone
  (let [live (live/create 2)
        entered (CountDownLatch. 1)
        release (CountDownLatch. 1)]
    (with-redefs [feed/advance (fn [run]
                                (when (= 1 (:round run))
                                  (.countDown entered)
                                  (.await release))
                                (let [n (inc (:round run))]
                                  (assoc run :round n :row {"status" "ok" "round" n})))]
      (try
        (read-feed live "seed=24&stop=1%2F4")
        (is (.await entered 5 TimeUnit/SECONDS))
        (let [before @(:current live)
              producer @(:producer live)]
          (is (= 1 (count (:rounds before))))
          (doseq [[query key reason]
                  [["seed=24&other=1%2F4" "other" "unknown setting"]
                   ["seed=24&stop=0.25" "stop" "expected an unsigned"]
                   ["seed=24&stop=1%ZZ4" "stop" "expected an unsigned"]
                   ["seed=24&stop=3%2F32" "stop" "outside the allowed"]
                   ["seed=24&stop=1%2F4&stop=0%2F1" "stop" "duplicate setting"]
                   ["seed=24&stop=1%2F4&%CE%B2.prior=2%2F1" "β.prior" "only one override"]
                   ["stop=1%2F4" "stop" "requires a seed"]]]
            (let [[status mime body] (live/http-response live query)
                  error (json/read-str body)
                  after @(:current live)]
              (is (= [400 "application/json"] [status mime]))
              (is (= #{"error" "key" "reason"} (set (keys error))))
              (is (= ["invalid-setting" key] (mapv error ["error" "key"])))
              (is (.contains (get error "reason") reason))
              (is (= (:run before) (:run after)))
              (is (= (count (:rounds before)) (count (:rounds after))))
              (is (identical? before after))
              (is (identical? producer @(:producer live))))))
        (finally (.countDown release)))
      (finish! live))))

(deftest failed-rows-end-the-run
  (doseq [status ["invalid" "refused" "indeterminate"]]
    (let [live (live/create 2)
          calls (atom 0)
          failed {"round" 1 "status" status "reason" "planted" "steps" []}]
      (with-redefs [feed/advance (fn [run] (swap! calls inc) (assoc run :row failed))]
        (read-feed live "seed=24&stop=1%2F4")
        (finish! live)
        (let [page (read-feed live nil)]
          (is (= "1/4" (get-in page ["settings" "stop"])))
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
    (doseq [query ["" "seed=" "seed=-1" "seed=-0" "seed=10000" "seed=24&seed=2" "seed=9.9"
                   "run=" "run=a&run=b" "from=-0" "seed=%2B24"
                   "seed=abc" "seed=9223372036854775808" "from=-1" "from=2&from=1"
                   "from=9223372036854775808" "seed=24&other=1"]]
      (is (= 400 (first (live/response live query)))))
    (is (nil? @(:producer live)))
    (is (nil? @(:current live)))))
