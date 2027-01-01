(ns ants.worker.board-feed
  "One bounded producer of checked board projections. Readers take a single snapshot."
  (:require [ants.board.round :as round]
            [ants.board.world :as world]
            [ants.worker.board-view :as view]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon2.aif.generic.record-values :as values])
  (:import [java.time Instant]))

(def settings
  {:seed 42 :size [15 15] :names [:alice :anna :amelia :ava :aurora :abigail]
   :cap 120 :page-size 20 :rounded 6})

(defn- engine-revision
  "The worker loads a local dependency. Use the v2 pin only when its
  generic tree matches that checkout. Never label dirty sources with a SHA."
  []
  (try
    (let [aliases (:aliases (edn/read-string (slurp "deps.edn")))
          worker (get-in aliases [:worker :replace-deps 'futon2/generic])
          pin (get-in aliases [:v2 :replace-deps 'futon2/generic :git/sha])
          root (:local/root worker)
          git (fn [& args]
                (let [{:keys [exit out]} (apply shell/sh "git" "-C" root args)]
                  (when (zero? exit) (str/trim out))))
          sha (or (:git/sha worker)
                  (when (and root (= "" (git "status" "--porcelain" "--untracked-files=all" "--" ".")))
                    (if (and pin (git "diff" "--quiet" pin "--" "."))
                      pin
                      (git "log" "-1" "--format=%H" "--" "."))))]
      (when (and sha (re-matches #"[0-9a-f]{40}" sha)) (subs sha 0 9)))
    (catch java.io.IOException _ nil)))

(defn- display-number [x]
  (let [scale (Math/pow 10 (:rounded settings))]
    (/ (Math/round (* scale (double x))) scale)))

(defn- policies [{:keys [G posterior]}]
  (when (and (= (count world/action-order) (count G) (count posterior))
             (every? number? (concat G posterior)))
    (mapv (fn [action g p]
            {:action action :G (display-number g) :posterior (display-number p)})
          world/action-order G posterior)))

(defn- midpoint-policies [{:keys [G posterior]}]
  ;; An indeterminate choice has intervals but no finished trial record.
  (let [point #(when (and (number? (:lo %)) (number? (:hi %)))
                 (values/record-point nil %))]
    (policies {:G (mapv point G) :posterior (mapv point posterior)})))

(defn- worker-row [name move carried?]
  (let [step (get-in move [:record :step 0])
        scores (if step (policies step) (midpoint-policies (:policy-enclosures move)))
        checks {:record (get-in move [:verdict :run])
                :counts (get-in move [:verdict :counts :QCountsValid])
                :completion (get-in move [:completion :status])
                :seam (get-in move [:chain :status])}
        row {:name name :ms (:ms move) :cue (:cue move) :cue-changed (boolean (:cue-change move))
             :cue-change (:cue-change move)
             :status (:status move) :reason (:reason move) :action (:action move)
             :policies scores :policy-source (when scores (if step :record :enclosure-midpoints))
             :checks checks}]
    (if (= :ok (:status move))
      (when (and (= :valid (:record checks) (:counts checks))
                 (= :ok (:completion checks))
                 (or (not carried?) (= :ok (:seam checks)))
                 (= (:cue move) (:obs step))
                 (= (:action move) (get world/action-order (:action step)))
                 (:policies row))
        row)
      (when (and (:status move) (:reason move) (nil? (:action move)) (some? (:cue move)))
        row))))

(defn- project [result previous]
  (let [frame (round/frame result)
        rows (mapv (fn [ant display]
                     (worker-row (:name display) (get-in result [:moves ant])
                                 (some? (get-in previous [ant :record]))))
                   (:order result) (:ants frame))]
    (when (and (view/valid? frame)
               (= (count (:names settings)) (count rows))
               (every? some? rows))
      {:revision (:round frame) :frame frame :workers rows})))

(defn- stop! [state reason]
  (swap! state assoc :done true :stop-reason reason))

(defn produce!
  "Run the producer synchronously. Only the current world and latest trials cross rounds."
  [{:keys [state cap nano-time now]}]
  (try
    (swap! state assoc :started-at (str (now)))
    (loop [board (world/board (:seed settings) (select-keys settings [:size :names]))
           workers {}]
      (let [start (nano-time)
            result (round/run-round board workers)
            elapsed (quot (- (nano-time) start) 1000000)
            completed (str (now))
            projection (project result workers)]
        (if (and projection (= (inc (:round board)) (:revision projection)))
          (let [last? (= cap (:revision projection))
                timed (assoc projection :computed-at completed :compute-ms elapsed)]
            (swap! state #(-> % (update :rounds conj timed) (assoc :done last?)))
            (when-not last?
              (recur (:world result) (:workers result))))
          (stop! state :invalid-round))))
    (catch Exception _
      (stop! state :round-computation-failed))))

(defn create
  "Create an idle feed. The smaller cap is for direct runs in tests."
  ([] (create (:cap settings)))
  ([cap] (create cap {}))
  ([cap {:keys [nano-time now] :or {nano-time #(System/nanoTime) now #(Instant/now)}}]
   (let [feed {:cap cap :nano-time nano-time :now now
               :state (atom {:rounds [] :done false :stop-reason nil
                             :engine (engine-revision) :started-at nil})}]
     (assoc feed :producer
            (delay
              (doto (Thread. #(produce! feed) "ants-board-rounds")
                (.setDaemon true)
                (.start)))))))

(defn start! [feed]
  (force (:producer feed)))

(defn- parse-from [query]
  (if (nil? query)
    1
    (when-let [[_ n] (re-matches #"from=([0-9]{1,19})" query)]
      (parse-long n))))

(defn response [feed query]
  (if-let [from (parse-from query)]
    (let [{:keys [rounds] :as snapshot} @(:state feed)
          computed (count rounds)
          start (min computed (max 0 (dec from)))
          end (min computed (+ start (:page-size settings)))]
      [200 (json/write-str
            (assoc snapshot
                   :seed (:seed settings) :size (:size settings)
                   :roster (mapv (comp str/capitalize name) (:names settings))
                   :release-rule (:doc (meta #'round/release-order))
                   :computed computed :cap (:cap feed) :rounded (:rounded settings)
                   :rounds (subvec rounds start end)))])
    [400 (json/write-str {:error "Use from= followed by a nonnegative whole round number."})]))
