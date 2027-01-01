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
           [java.util.concurrent LinkedBlockingQueue TimeUnit]
           [java.util HexFormat]
           [java.time Instant]))

(defn- read-feed [board query]
  (let [[status body] (feed/response board query)]
    (is (= 200 status))
    (json/read-str body :key-fn keyword)))

(defn- producer [board]
  (:producer @(:current board)))

(defn- finish! [board]
  (read-feed board "from=1")
  (let [thread (producer board)]
    (.join ^Thread thread 30000)
    (is (not (.isAlive ^Thread thread)))))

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
      (finish! board))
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
        (doseq [bad [(dissoc page :seed) (assoc page :seed -1) (assoc page :seed 10000)
                     (assoc page :seed "42") (dissoc page :started-at) (assoc page :started-at "now")]]
          (is (nil? (playback/accept {} bad))))
        (is (nil? (playback/accept partial (assoc (read-feed board "from=2") :seed 43))))
        (is (nil? (playback/accept partial (assoc (read-feed board "from=2") :started-at (str (Instant/now))))))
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
      (finish! board))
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
          (finish! board))
        (is (= 1 @calls))
        (is (= {:computed 0 :rounds [] :done true :stop-reason reason}
               (select-keys (read-feed board nil) [:computed :rounds :done :stop-reason])))))))

(deftest watched-demand-and-replacement
  (let [clock (atom 0)
        start (Instant/parse "2027-01-01T10:00:00Z")
        board (feed/create 120 {:nano-time #(* 1000000 @clock) :now #(.plusMillis start @clock)})
        original (producer board)
        waiting (LinkedBlockingQueue.)
        wait! @#'feed/wait-for-read!
        run round/run-round
        calls (atom [])
        paused-at #(is (= % (.poll waiting 30 TimeUnit/SECONDS)))]
    (try
      (with-redefs-fn
        {#'feed/wait-for-read! (fn [state]
                                (.add waiting (count (:rounds @state)))
                                (wait! state))
         #'round/run-round (fn [world workers]
                             (let [result (run world workers)]
                               (swap! calls conj (:round world))
                               (when (= 4 (:round world)) (swap! clock + 20000))
                               result))}
        (fn []
          (is (= Thread$State/NEW (.getState ^Thread original)))
          (let [first-page (read-feed board "seed=42&from=1")]
            (is (= [42 0 (str start)] ((juxt :seed :computed :started-at) first-page)))
            (is (= first-page (playback/accept {} first-page))))
          (paused-at 4)
          (is (= [0 1 2 3] @calls))
          (is (= 4 (:computed (read-feed board "from=1&seed=42"))))
          (is (identical? original (producer board)))
          (paused-at 4)
          (reset! clock 19001)
          (let [[status body] (feed/response board "seed=0&from=1")
                busy (json/read-str body :key-fn keyword)]
            (is (= 409 status))
            (is (= {:seed 42 :started-at (str start) :retry-after-s 1} busy))
            (is (re-find #"Seed 42.*1 second" (playback/busy-message busy)))
            (is (nil? (playback/busy-message (assoc busy :retry-after-s 0)))))
          (is (= 42 (:seed (read-feed board "from=5"))))
          (paused-at 5)
          (is (= [0 1 2 3 4] @calls))
          (is (= 5 (:computed (read-feed board "from=2"))))
          (paused-at 8)
          (is (= (range 8) @calls))
          (swap! clock + 20000)
          (let [new-page (read-feed board "seed=0&from=1")]
            (is (= [0 0] ((juxt :seed :computed) new-page)))
            (is (not= (str start) (:started-at new-page)))
            (is (not (.isAlive ^Thread original)))
            (is (not (identical? original (producer board))))
            (is (= new-page (playback/accept {} new-page))))
          (paused-at 4)))
      (finally (#'feed/retire! @(:current board))))))

(deftest completed-runs-can-be-replaced-and-repeated
  (let [board (feed/create 2)
        run round/run-round
        records (atom [])]
    (with-redefs [round/run-round (fn [world workers]
                                    (let [result (run world workers)]
                                      (swap! records conj (mapv :record (vals (:workers result))))
                                      result))]
      (let [run-seed (fn [seed]
                       (let [old (producer board)
                             first-page (read-feed board (str "seed=" seed "&from=1"))]
                         (is (= seed (:seed first-page)))
                         (is (not (.isAlive ^Thread old)))
                         (.join ^Thread (producer board) 30000)
                         (let [page (read-feed board nil)]
                           (is (:done page))
                           (is (= 2 (:computed page)))
                           (is (= page (playback/accept {} page)))
                           (mapv :frame (:rounds page)))))
            first-run (run-seed 9999)]
        (run-seed 0)
        (is (= first-run (run-seed 9999)))
        (is (= (subvec @records 0 2) (subvec @records 4 6)))))))

(deftest pages-remain-bounded
  (let [board (feed/create)
        state (:state @(:current board))]
    (swap! state assoc :done true :rounds (mapv #(hash-map :revision %) (range 1 31)))
    (is (= (range 5 25) (map :revision (:rounds (read-feed board "from=5")))))
    (is (= (range 1 21) (map :revision (:rounds (read-feed board "from=0")))))))

(deftest http-route-is-read-only
  (let [board (feed/create 1)]
    (with-redefs-fn {#'server/board board}
      #(is (= [200 "application/json"] (take 2 (server/route "GET" "/board/rounds" "from=1")))))
    (.join ^Thread (producer board) 30000)
    (is (not (.isAlive ^Thread (producer board)))))
  (doseq [method ["POST" "PUT" "HEAD" "DELETE"]]
    (is (= 405 (first (server/route method "/board/rounds" "from=1")))))
  (doseq [query ["" "from=" "from=-1" "from=1.5" "from=2&from=3" "from=9223372036854775808"
                 "seed=" "seed=-1" "seed=10000" "seed=1.5" "seed=abc" "seed=1&seed=2"
                 "seed=4&from=1&other=3" "seed=2&from=1&" "seed" "seed=9999999999999999999999"]]
    (let [[status mime body] (server/route "GET" "/board/rounds" query)]
      (is (= [400 "text/plain"] [status mime]))
      (is (re-find #"whole number" body)))))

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
