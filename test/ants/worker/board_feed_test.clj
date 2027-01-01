(ns ants.worker.board-feed-test
  (:require [ants.board.model :as model]
            [ants.board.round :as round]
            [ants.worker.board-feed :as feed]
            [ants.worker.board-playback :as playback]
            [ants.worker.board-view :as view]
            [ants.worker.server :as server]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]
           [java.time Instant]))

(defn- read-feed [board query]
  (let [[status body] (feed/response board query)]
    (is (= 200 status))
    (json/read-str body :key-fn keyword)))

(deftest checked-rounds-are-published-in-order
  (let [clock (atom 0)
        start (Instant/parse "2027-01-01T10:00:00Z")
        board (feed/create 3 {:nano-time #(* 1000000 @clock)
                              :now #(.plusMillis start @clock)})
        run round/run-round]
    (with-redefs [round/run-round (fn [world workers]
                                    (let [result (run world workers)]
                                      (swap! clock + (nth [2300 8100 7900] (:round world)))
                                      result))]
      (feed/produce! board))
    (let [{:keys [seed size roster computed cap done rounded rounds release-rule
                  engine started-at]} (read-feed board "from=1")]
      (is (= (str start) started-at))
      (is (re-matches #"[0-9a-f]{9}" engine))
      (is (= [2300 8100 7900] (mapv :compute-ms rounds)))
      (is (= (mapv #(str (.plusMillis start %)) [2300 10400 18300])
             (mapv :computed-at rounds)))
      (is (= 42 seed))
      (is (= [15 15] size))
      (is (= ["Alice" "Anna" "Amelia" "Ava" "Aurora" "Abigail"] roster))
      (is (= (:doc (meta #'round/release-order)) release-rule))
      (is (= 3 computed cap))
      (is done)
      (is (= 6 rounded))
      (is (= [1 2 3] (mapv :revision rounds)))
      (doseq [{:keys [revision frame workers]} rounds]
        (is (view/valid? frame))
        (is (= revision (:round frame)))
        (is (= roster (mapv :name workers)))
        (doseq [[worker ant] (map vector workers (:ants frame))]
          (is (nat-int? (:ms worker)))
          (is (= "ok" (:status worker)))
          (is (= "record" (:policy-source worker)))
          (is (= (:action ant) (:action worker)))
          (is (<= 0 (:cue worker) 7))
          (is (boolean? (:cue-changed worker)))
          (is (= {:record "valid" :counts "valid" :completion "ok"
                  :seam (when (> revision 1) "ok")}
                 (:checks worker)))
          (is (= ["exploit" "explore" "follow" "return"] (mapv :action (:policies worker))))
          (is (every? #(and (number? (:G %)) (number? (:posterior %))) (:policies worker)))
          (is (nil? (:record worker)))))
      (is (= [1.957931 1.953709 2.496383 2.319571]
             (mapv :G (get-in rounds [0 :workers 0 :policies]))))
      (is (= [0.304468 0.305756 0.177703 0.212072]
             (mapv :posterior (get-in rounds [0 :workers 0 :policies]))))
      (let [page (read-feed board "from=1")
            partial (playback/accept {} (assoc page :rounds [(first rounds)]))]
        (is (not (playback/finished? partial)))
        (is (= page (playback/accept partial (read-feed board "from=2"))))
        (is (playback/finished? (playback/accept {} page)))
        (is (nil? (playback/accept {} (read-feed board "from=2"))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 1 :frame :ants 0 :cell] [15 7]))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 1 :compute-ms] -1))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 1 :workers 0 :ms] -1))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 1 :workers] 6))))
        (is (nil? (playback/accept {} (update-in page [:rounds 1] dissoc :computed-at))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 0 :workers 0 :action] "follow"))))
        (is (nil? (playback/accept {} (assoc-in page [:rounds 0 :workers 0 :checks :record] "invalid")))))
      (is (= (subvec rounds 1) (:rounds (read-feed board "from=2"))))
      (is (= {:computed 3 :rounds []}
             (select-keys (read-feed board "from=9223372036854775807") [:computed :rounds]))))))

(deftest failures-and-indeterminate-actions-stay-visible
  (let [board (feed/create 2)
        run round/run-round
        uniform (assoc model/initial-counts :a (vec (repeat 8 (vec (repeat 8 1)))))]
    (with-redefs [round/run-round
                  (fn [world workers]
                    (run world (if (zero? (:round world))
                                 {:amelia {:counts uniform}}
                                 (update-in workers [:anna :record :dAfter 0] inc))))]
      (feed/produce! board))
    (let [page (read-feed board nil)
          [first-round next-round] (:rounds page)
          amelia (get-in first-round [:workers 2])
          anna (get-in next-round [:workers 1])]
      (is (= page (playback/accept {} page)))
      (is (= "indeterminate" (:status amelia)))
      (is (= "action-masses-overlap" (:reason amelia)))
      (is (= "enclosure-midpoints" (:policy-source amelia)))
      (is (= 4 (count (:policies amelia))))
      (is (nil? (get-in amelia [:checks :record])))
      (is (nil? (:action amelia)))
      (is (= "refused" (:status anna)))
      (is (nat-int? (:ms anna)))
      (is (nat-int? (:ms amelia)))
      (is (= "5 of 6 trials checked" (playback/trial-count (:workers first-round))))
      (is (= "not-finish-result" (:reason anna)))
      (is (nil? (:policies anna)))
      (is (= 1 (:cue anna)))
      (is (nil? (:action anna)))
      (is (nil? (get-in next-round [:frame :ants 1 :action])))
      (is (= (get-in first-round [:frame :ants 1 :cell]) (get-in next-round [:frame :ants 1 :cell])))
      (is (= "explore" (get-in next-round [:workers 0 :action])))
      (is (view/valid? (:frame next-round))))))

(deftest invalid-round-stops-without-publishing
  (let [run round/run-round]
    (doseq [[reason change] [["invalid-round" #(assoc-in % [:moves :alice :verdict :run] :invalid)]
                             ["invalid-round" #(assoc-in % [:world :home] [-1 -1])]
                             ["round-computation-failed" (fn [_] (throw (ex-info "test" {})))]]]
      (let [board (feed/create 3)
            calls (atom 0)]
        (with-redefs [round/run-round (fn [world workers]
                                       (swap! calls inc)
                                       (change (run world workers)))]
          (feed/produce! board))
        (is (= 1 @calls))
        (is (= {:computed 0 :rounds [] :done true :stop-reason reason}
               (select-keys (read-feed board nil) [:computed :rounds :done :stop-reason])))))))

(deftest reads-are-bounded-and-never-start-the-engine
  (let [board (feed/create)]
    (with-redefs [round/run-round (fn [& _] (throw (ex-info "unexpected computation" {})))]
      (is (= {:computed 0 :rounds [] :done false :cap 120}
             (select-keys (read-feed board "from=1") [:computed :rounds :done :cap])))
      (is (not (realized? (:producer board))))
      (is (not (playback/finished? (playback/accept {} (read-feed board nil)))))
      (swap! (:state board) assoc :rounds (mapv #(hash-map :revision %) (range 1 31)))
      (is (= (range 5 25) (map :revision (:rounds (read-feed board "from=5")))))
      (is (= (range 1 21) (map :revision (:rounds (read-feed board "from=0"))))))))

(deftest one-background-producer
  (let [board (feed/create 1)
        started (promise)
        release (promise)]
    (with-redefs [feed/produce! (fn [_] (deliver started (Thread/currentThread))
                                 (deref release 5000 nil))]
      (let [worker (feed/start! board)]
        (try
          (is (identical? worker (deref started 2000 nil)))
          (is (.isAlive worker))
          (is (identical? worker (feed/start! board)))
          (is (= [] (:rounds (read-feed board "from=1"))))
          (finally
            (deliver release true)
            (.join worker 2000)))
        (is (not (.isAlive worker)))
        (is (identical? worker (feed/start! board)))))))

(deftest http-route-is-read-only
  (is (= [200 "application/json"] (take 2 (server/route "GET" "/board/rounds" "from=1"))))
  (doseq [method ["POST" "PUT" "HEAD" "DELETE"]]
    (is (= 405 (first (server/route method "/board/rounds" "from=1")))))
  (doseq [query ["" "from=" "from=-1" "from=1.5" "from=2&from=3" "seed=2" "from=9223372036854775808"]]
    (is (= 400 (first (server/route "GET" "/board/rounds" query))))))

(deftest timing-labels-follow-the-viewed-round
  (let [feed {:computed 7 :done false}]
    (is (= "live: waiting for round 8" (playback/round-state feed 7 true)))
    (is (= "stored round from this run" (playback/round-state feed 6 true)))
    (is (= "stored round from this run" (playback/round-state (assoc feed :done true) 7 true)))
    (is (= "stored round from this run" (playback/round-state feed 7 false)))))

(deftest board-assets-and-cues
  (let [[status mime page] (server/route "GET" "/board" nil)]
    (is (= [200 "text/html"] [status mime]))
    (is (re-find #"src=\"board.js\"" page))
    (is (re-find #"href=\"board.css\"" page))
    (is (not (re-find #"frames.json|scripted" page))))
  (is (= [200 "text/css"] (take 2 (server/route "GET" "/board.css" nil))))
  (doseq [path ["/board" "/board.js" "/board.css"]]
    (is (= 405 (first (server/route "POST" path nil)))))
  (is (= ["Home · Empty" "Open ground · Empty" "Food · Empty" "Trail · Empty"
          "Home · Carrying food" "Open ground · Carrying food"
          "Food · Carrying food" "Trail · Carrying food"]
         (mapv playback/cue-text (range 8)))))

(deftest seed-42-episode-keeps-its-previous-bytes
  ;; SHA-256 of the UTF-8 response body on a3cfc11, before the board route.
  (let [[status mime body] (server/route "GET" "/episode" "seed=42")
        bytes (.getBytes ^String body StandardCharsets/UTF_8)
        digest (.digest (MessageDigest/getInstance "SHA-256") bytes)]
    (is (= [200 "application/json"] [status mime]))
    (is (= "858afe413124f4b179354e9fbea6ec927f05b64efa3cd0d7e3953372ebbeffe5"
           (.formatHex (HexFormat/of) digest)))))
