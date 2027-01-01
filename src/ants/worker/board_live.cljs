(ns ants.worker.board-live
  (:require [ants.worker.board-playback :as playback]
            [ants.worker.board-ui :as board]
            [clojure.string :as str]))

(defn- element [id] (.getElementById js/document id))
(defn- text! [id text] (set! (.-textContent (element id)) text))
(defn- hide! [id hidden] (set! (.-hidden (element id)) hidden))
(defn- disable! [id disabled] (set! (.-disabled (element id)) disabled))

(defn- append! [parent tag text]
  (let [node (.createElement js/document tag)]
    (set! (.-textContent node) text)
    (.appendChild parent node)))

(defn- failure [{:keys [name status reason]}]
  (str name " · " status " · " reason))

(defn- seconds [ms] (str (.toFixed (/ ms 1000) 1) " s"))

(defn- decision! [{:keys [name cue cue-changed action status policies policy-source checks ms] :as worker}
                  revision rounded]
  (hide! "decision" false)
  (text! "worker-name" name)
  (text! "worker-time" (when (some? ms) (str "Turn · " (seconds ms))))
  (text! "cue" (str "Cue at round start · " (playback/cue-text cue)
                    (cond (and cue-changed (= cue (get-in worker [:cue-change :old])))
                          (str " · Changed before moving to " (playback/cue-text (get-in worker [:cue-change :new])))
                          (= revision 1) " · First turn"
                          cue-changed " · Changed since last turn"
                          :else " · Unchanged since last turn")))
  (text! "outcome" (if (= status "ok") (str "Chosen action · " action)
                       (str (failure worker) " · No action enacted.")))
  (hide! "scores" (nil? policies))
  (text! "source" (if (= policy-source "enclosure-midpoints")
                    "Midpoints of intervals. No action was enacted."
                    "Scores from the trial record."))
  (text! "precision" (str "Lower G is better. Values rounded to " rounded " decimal places."))
  (let [body (element "policies") list (element "checks")]
    (.replaceChildren body)
    (.replaceChildren list)
    (doseq [{policy :action :keys [G posterior]} policies]
      (let [row (append! body "tr" "")
            chosen? (= policy action)]
        (when chosen? (.setAttribute row "aria-current" "true"))
        (append! row "th" (str policy (when chosen? " ✓")))
        (append! row "td" (.toFixed G rounded))
        (append! row "td" (.toFixed posterior rounded))))
    (doseq [[key label] [[:record "Record"] [:counts "Counts"] [:completion "Completion"] [:seam "Seam"]]]
      (append! list "dt" label)
      (append! list "dd" (or (get checks key) (if (and (= key :seam) (= revision 1))
                                                 "First turn" "Not checked"))))))

(defonce state (atom {:feed {} :index 0 :playing true}))
(defonce timer (atom nil))
(def draw! (board/mount! (element "board") (element "status")))

(defn- current []
  (get-in @state [:feed :rounds (:index @state)]))

(defn- timing! []
  (when-let [{:keys [computed-at compute-ms revision workers]} (current)]
    (let [age (max 0 (quot (- (js/Date.now) (js/Date.parse computed-at)) 1000))]
      (text! "timing" (str "Computed on the server at " (subs computed-at 11 19) " UTC, "
                           age " s ago, in " (seconds compute-ms) " (" (playback/trial-count workers) ") · "
                           (playback/round-state (:feed @state) revision (:playing @state))))
      (hide! "timing" false))))

(defn- render-round! []
  (when-let [{:keys [revision frame workers]} (current)]
    (let [failures (remove #(= "ok" (:status %)) workers)]
      (text! "round" (str "Round " revision))
      (text! "failures" (str/join " · " (map failure failures)))
      (hide! "failures" (empty? failures))
      (draw! frame))))

(defn- at-end? [{:keys [feed index]}]
  (>= (inc index) (count (:rounds feed))))

(defn- controls! []
  (let [{:keys [feed index playing error]} @state
        {:keys [computed cap done stop-reason engine]} feed
        finished (and (at-end? @state) (playback/finished? feed))]
    (disable! "back" (zero? index))
    (disable! "next" (at-end? @state))
    (disable! "play" (or finished (nil? (current)) error))
    (text! "play" (if (and playing (not finished)) "Pause" "Play"))
    (text! "engine" (when engine (str "(" engine ")")))
    (timing!)
    (text! "progress"
           (str (when cap (str computed " of " cap " computed. "))
                (cond error error
                      stop-reason (str "Stopped · " stop-reason)
                      done "Complete."
                      (nil? (current)) "The ants are computing their first round."
                      :else "")))))

(declare schedule!)

(defn- refuse! [message]
  (reset! state {:feed {} :index 0 :playing false :error message})
  (draw! nil)
  (hide! "decision" true)
  (hide! "failures" true)
  (hide! "timing" true)
  (text! "round" "Refused")
  (controls!))

(defn- fetch! []
  (let [from (inc (count (get-in @state [:feed :rounds])))]
    (swap! state assoc :pending true)
    (-> (js/fetch (str "board/rounds?from=" from) #js {:cache "no-store"})
        (.then (fn [response]
                 (if (.-ok response) (.json response)
                     (throw (js/Error. "Could not read rounds.")))))
        (.then (fn [body]
                 (if-let [feed (playback/accept (:feed @state) (js->clj body :keywordize-keys true))]
                   (do (swap! state assoc :feed feed :pending false :last-response (js/performance.now))
                       (when (= from 1) (render-round!))
                       (schedule!))
                   (refuse! "Invalid board reply."))))
        (.catch #(refuse! "Could not read the board feed.")))))

(defn- step! [delta]
  (let [next-index (+ (:index @state) delta)]
    (when (get-in @state [:feed :rounds next-index])
      (swap! state assoc :index next-index)
      (render-round!)))
  (schedule!))

(defn- schedule! []
  (js/clearTimeout @timer)
  (let [{:keys [playing pending feed last-response]} @state]
    (when (and (at-end? @state) (playback/finished? feed))
      (swap! state assoc :playing false))
    (controls!)
    (when (and playing (not pending))
      (cond
        (not (at-end? @state)) (reset! timer (js/setTimeout #(step! 1) 2400))
        (not (playback/finished? feed))
        (let [wait (if (> (:computed feed) (count (:rounds feed)))
                     0 (max 0 (js/Math.ceil (- 5000 (- (js/performance.now) last-response)))))]
          (reset! timer (js/setTimeout fetch! wait)))))))

(defn- manual! [delta]
  ;; A key at the frontier must not cancel the poll for a missing round.
  (when (get-in @state [:feed :rounds (+ (:index @state) delta)])
    (swap! state assoc :playing false)
    (step! delta)))

(.addEventListener (element "board") "board-select"
  (fn [event]
    (let [name (.. event -detail -name)
          {:keys [workers revision]} (current)]
      (decision! (first (filter #(= name (:name %)) workers)) revision (get-in @state [:feed :rounded])))))
(.addEventListener (element "back") "click" #(manual! -1))
(.addEventListener (element "next") "click" #(manual! 1))
(.addEventListener (element "play") "click" #(do (swap! state update :playing not) (schedule!)))
(.addEventListener js/document "keydown"
  (fn [event]
    (case (.-key event)
      "ArrowLeft" (manual! -1)
      "ArrowRight" (manual! 1)
      nil)))
(js/setInterval timing! 1000)
(fetch!)
