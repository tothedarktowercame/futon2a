(ns ants.worker.board-feed
  "One bounded producer of checked board projections. Readers take a single snapshot."
  (:require [ants.board.round :as round]
            [ants.board.world :as world]
            [ants.worker.board-playback :as playback]
            [ants.worker.board-view :as view]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon2.aif.generic.record-values :as values])
  (:import [java.time Instant]))

(def settings
  {:seed 42 :size [15 15] :names [:alice :anna :amelia :ava :aurora :abigail]
   :cap 120 :ahead 3 :idle-seconds 20 :page-size 20 :rounded 6})

(def ^:private idle-ns (* 1000000000 (:idle-seconds settings)))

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

(defn- point
  "The single number a record field stands for: an exact number, the :value of
  a computed engine result, or the midpoint of a {:lo :hi} interval."
  [x]
  (cond
    (number? x) x
    (and (map? x) (number? (:value x))) (:value x)
    (and (map? x) (number? (:lo x)) (number? (:hi x))) (values/record-point nil x)))

(defn- display-value [x]
  (some-> (point x) display-number))

(defn- labelled
  "A distribution as [{:name … :value …}], in the engine's index order."
  [labels xs]
  (mapv (fn [label x] {:name label :value (display-value x)}) labels xs))

(defn- changed-cells
  "The state-first count cells this move changed. The full 8×8 matrices twice
  over made a page of 20 rounds about 600 KB; only the changed cells teach."
  [before after]
  (vec (for [[state row-before row-after] (map vector world/observation-order before after)
             [cue b a] (map vector world/observation-order row-before row-after)
             :when (not= b a)]
         {:state state :cue cue :before (display-value b) :after (display-value a)})))

(defn- count-changes
  "The learning counts before and after this move, where the record carries them."
  [record]
  (let [counts (:wholeCounts record)]
    (cond-> {}
      (and (:aBefore counts) (:aAfter counts))
      (assoc "a" {:changed (changed-cells (:aBefore counts) (:aAfter counts))})
      (and (:cBefore counts) (:cAfter counts))
      (assoc "c" {:before (labelled world/observation-order (:cBefore counts))
                  :after (labelled world/observation-order (:cAfter counts))})
      (and (:dBefore record) (:dAfter record))
      (assoc "d" {:before (labelled world/observation-order (:dBefore record))
                  :after (labelled world/observation-order (:dAfter record))})
      (and (:eBefore record) (:eAfter record))
      (assoc "e" {:before (labelled world/action-order (:eBefore record))
                  :after (labelled world/action-order (:eAfter record))})
      (every? #(number? (record %)) [:etaA :etaC :etaE])
      (assoc "η" {"A" (display-value (:etaA record))
                  "C" (display-value (:etaC record))
                  "E" (display-value (:etaE record))})
      (every? #(number? (record %)) [:omegaA :omegaC :omegaD :omegaE])
      (assoc "ω" {"A" (display-value (:omegaA record))
                  "C" (display-value (:omegaC record))
                  "D" (display-value (:omegaD record))
                  "E" (display-value (:omegaE record))}))))

(defn- variable-values
  "The AIF variables of one checked move, keyed by the supplement's variable ids."
  [move step]
  (let [obs (:obs step)
        beta (point (:beta step))]
    (merge
     {"o" {:index obs :name (get world/observation-order obs)}
      "u" (get world/action-order (:action step))
      "Q(s)" (labelled world/observation-order (:stateEstimate step))
      ;; A is state-first (each row a cue distribution). The update used the
      ;; received cue's column: its likelihood under each state.
      "A" (labelled world/observation-order (mapv #(nth % obs) (:A step)))
      "C" (labelled world/observation-order (first (:C step)))
      "D" (labelled world/observation-order (:D step))
      "E" (labelled world/action-order (:E step))
      "policies" (mapv (fn [action f g risk ambiguity novelty posterior]
                         {"action" action "F" (display-value f) "G" (display-value g)
                          "G.risk" (display-value risk)
                          "G.ambiguity" (display-value ambiguity)
                          "G.novelty" (display-value novelty)
                          "Q(π)" (display-value posterior)})
                       world/action-order (:F step) (:G step) (:risk step)
                       (:ambiguity step) (:novelty step) (:posterior step))
      "β" (some-> beta display-number)
      "γ" (when (and beta (not (zero? beta))) (display-number (/ 1 beta)))}
     (count-changes (:record move)))))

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
        (assoc row :variables (variable-values move step)
                   :variables-source "record step 0"))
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

(defn- remaining-ns [{:keys [last-read]} now]
  (if last-read (max 0 (- idle-ns (- now last-read))) 0))

(defn- wait-for-read! [state]
  (.wait state))

(defn- await-demand! [state nano-time]
  (locking state
    (loop []
      (let [{:keys [retired done highest rounds] :as snapshot} @state]
        (cond
          (or retired done) false
          (and (< (count rounds) (+' highest (:ahead settings)))
               (pos? (remaining-ns snapshot (nano-time)))) true
          :else (do (wait-for-read! state) (recur)))))))

(defn- produce! [{:keys [cap nano-time now]} state]
  (try
    (loop [board (world/board (:seed @state) (select-keys settings [:size :names]))
           workers {}]
      (when (await-demand! state nano-time)
        (let [start (nano-time)
              result (round/run-round board workers)
              elapsed (quot (- (nano-time) start) 1000000)
              completed (str (now))
              projection (project result workers)]
          (if (and projection (= (inc (:round board)) (:revision projection)))
            (let [last? (= cap (:revision projection))
                  timed (assoc projection :computed-at completed :compute-ms elapsed)]
              (locking state
                (when-not (:retired @state)
                  (swap! state #(-> % (update :rounds conj timed) (assoc :done last?)))))
              (when-not last?
                (recur (:world result) (:workers result))))
            (stop! state :invalid-round)))))
    (catch Exception _
      (stop! state :round-computation-failed))))

(defn- new-run [{:keys [now engine] :as feed} seed]
  (let [state (atom {:seed seed :started-at (str (now)) :engine engine
                     :rounds [] :highest 0 :done false :stop-reason nil})
        producer (doto (Thread. #(produce! feed state) "ants-board-rounds")
                   (.setDaemon true))]
    {:state state :producer producer}))

(defn create
  "Create an idle feed. The smaller cap and injectable clocks are for tests."
  ([] (create (:cap settings)))
  ([cap] (create cap {}))
  ([cap {:keys [nano-time now] :or {nano-time #(System/nanoTime) now #(Instant/now)}}]
   (let [feed {:cap cap :nano-time nano-time :now now :engine (engine-revision)}]
     (assoc feed :current (atom (new-run feed (:seed settings)))))))

(defn- retire! [{:keys [state producer]}]
  (locking state
    (swap! state assoc :retired true)
    (.notifyAll state))
  ;; Never join while holding the monitor the producer needs to exit.
  (.join ^Thread producer))

(defn- parse-query [query]
  (let [parts (if (nil? query) [] (str/split query #"&" -1))
        fields (into {} (keep #(some-> (re-matches #"(seed|from)=([0-9]+)" %) (subvec 1))) parts)]
    (when (= (count parts) (count fields))
      (let [seed (get fields "seed")
            from (get fields "from" "1")]
        (when (and (or (nil? seed) (playback/valid-seed? (parse-long seed)))
                   (parse-long from))
          {:seed (some-> seed parse-long) :from (parse-long from)})))))

(defn- page [cap {:keys [rounds] :as snapshot} from]
  (let [computed (count rounds)
        start (min computed (max 0 (dec from)))
        end (min computed (+ start (:page-size settings)))]
    (assoc (select-keys snapshot [:seed :started-at :engine :done :stop-reason])
           :size (:size settings)
           :roster (mapv (comp str/capitalize name) (:names settings))
           :release-rule (:doc (meta #'round/release-order))
           :computed computed :cap cap :rounded (:rounded settings)
           :rounds (subvec rounds start end))))

(defn- read-run! [{:keys [cap nano-time]} {:keys [state producer]} from]
  (locking state
    (let [snapshot (swap! state #(-> % (assoc :last-read (nano-time))
                                     (update :highest max from)))]
      (when (= Thread$State/NEW (.getState ^Thread producer))
        (.start ^Thread producer))
      (.notifyAll state)
      (page cap snapshot from))))

(defn- request! [{:keys [current nano-time] :as feed} {:keys [seed from]}]
  ;; Serialize handoffs and reads. Only the producer and its readers share state.
  (locking current
    (let [run @current
          snapshot @(:state run)
          remaining (remaining-ns snapshot (nano-time))]
      (cond
        (or (nil? seed) (= seed (:seed snapshot)))
        [200 (read-run! feed run from)]

        (or (:done snapshot) (zero? remaining))
        (do (retire! run)
            (let [next-run (reset! current (new-run feed seed))]
              [200 (read-run! feed next-run from)]))

        :else
        [409 (assoc (select-keys snapshot [:seed :started-at])
                    :retry-after-s (quot (+ remaining 999999999) 1000000000))]))))

(defn response [feed query]
  (if-let [request (parse-query query)]
    (let [[status body] (request! feed request)]
      [status (json/write-str body)])
    [400 (str "Use seed= followed by a whole number from 0 to " playback/max-seed
              " and from= followed by a nonnegative whole round number.")]))
