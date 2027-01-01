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
  (let [{:keys [feed index playing error pending]} @state
        {:keys [computed cap done stop-reason engine seed]} feed
        finished (and (at-end? @state) (playback/finished? feed))]
    (disable! "new-run" pending)
    (text! "current-seed" (when (some? seed) (str "Current seed " seed)))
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

(defn- clear-board! []
  (draw! nil)
  (text! "status" "")
  (hide! "decision" true)
  (hide! "failures" true)
  (hide! "timing" true)
  (text! "round" "Round —"))

(defn- refuse! [message]
  (reset! state {:feed {} :index 0 :playing false :error message})
  (clear-board!)
  (text! "round" "Refused")
  (controls!))

(defn- message! [text]
  (text! "run-message" text)
  (hide! "run-message" (nil? text)))

(defn- receive! [requested new? status body]
  (let [page (js->clj body :keywordize-keys true)
        previous (if new? {} (:feed @state))]
    (cond
      (= status 409)
      (if-let [message (playback/busy-message page)]
        (do (swap! state assoc :playing false :pending false)
            (message! message)
            (schedule!))
        (refuse! "Invalid board reply."))

      (and (= status 200) (or (nil? requested) (= requested (:seed page))))
      (if-let [feed (playback/accept previous page)]
        (let [follow (or new? (:follow @state))
              index (if follow (max 0 (dec (count (:rounds feed)))) (:index @state))]
          (when new? (clear-board!))
          (when (empty? previous) (set! (.-value (element "seed")) (:seed feed)))
          (swap! state assoc :feed feed :pending false :last-response (js/performance.now)
                 :index index :follow follow :error nil :playing (or new? (:playing @state)))
          (when (or new? (empty? (:rounds previous)) (and follow (seq (:rounds page))))
            (render-round!))
          (schedule!))
        (refuse! "Invalid board reply."))

      :else (refuse! "Invalid board reply."))))

(defn- fetch! [seed new?]
  (let [from (if new? 1 (inc (count (get-in @state [:feed :rounds]))))
        url (str "board/rounds?" (when (some? seed) (str "seed=" seed "&")) "from=" from)]
    (swap! state assoc :pending true)
    (disable! "new-run" true)
    (-> (js/fetch url #js {:cache "no-store"})
        (.then (fn [response]
                 (let [status (.-status response)]
                   (if (or (= status 200) (= status 409))
                     (.then (.json response) #(receive! seed new? status %))
                     (throw (js/Error. "Could not read rounds."))))))
        (.catch #(refuse! "Could not read the board feed.")))))

(defn- new-run! [event]
  (.preventDefault event)
  (let [seed (.-valueAsNumber (element "seed"))]
    (when (and (not (:pending @state)) (playback/valid-seed? seed))
      (js/clearTimeout @timer)
      (message! nil)
      (fetch! seed true))))

(defn- step! [delta]
  (let [next-index (+ (:index @state) delta)]
    (when (get-in @state [:feed :rounds next-index])
      (swap! state assoc :index next-index)
      (render-round!)))
  (schedule!))

(defn- schedule! []
  (js/clearTimeout @timer)
  (let [{:keys [playing pending feed last-response follow]} @state]
    (when (and (at-end? @state) (playback/finished? feed))
      (swap! state assoc :playing false))
    (controls!)
    (when (and playing (not pending))
      (cond
        (not (at-end? @state)) (reset! timer (js/setTimeout #(step! 1) 2400))
        (not (playback/finished? feed))
        (let [wait (if (> (:computed feed) (count (:rounds feed)))
                     0 (max 0 (js/Math.ceil (- (if follow 700 5000)
                                               (- (js/performance.now) last-response)))))]
          (reset! timer (js/setTimeout #(fetch! (:seed feed) false) wait)))))))

(defn- manual! [delta]
  ;; A key at the frontier must not cancel the poll for a missing round.
  (when (get-in @state [:feed :rounds (+ (:index @state) delta)])
    (swap! state assoc :playing false :follow false)
    (step! delta)))

(.addEventListener (element "board") "board-select"
  (fn [event]
    (let [name (.. event -detail -name)
          {:keys [workers revision]} (current)]
      (decision! (first (filter #(= name (:name %)) workers)) revision (get-in @state [:feed :rounded])))))
(.addEventListener (element "back") "click" #(manual! -1))
(.addEventListener (element "next") "click" #(manual! 1))
(.addEventListener (element "play") "click" #(do (message! nil) (swap! state update :playing not) (schedule!)))
(.addEventListener (element "run") "submit" new-run!)
(set! (.-min (element "seed")) "0")
(set! (.-max (element "seed")) (str playback/max-seed))
(.addEventListener js/document "keydown"
  (fn [event]
    (when-not (= (.-target event) (element "seed"))
      (case (.-key event)
        "ArrowLeft" (manual! -1)
        "ArrowRight" (manual! 1)
        nil))))
(js/setInterval timing! 1000)
(fetch! nil false)
