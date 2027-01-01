(ns ants.worker.board-live
  "The live board, mountable in a host page: (mount root-element base-url).
  Builds its DOM inside the root, fetches base + \"board/rounds?...\", styles
  itself under the .ants-board class, and dispatches \"ants:turn\" and
  \"ants:variable\" CustomEvents from the root. Nothing runs at load."
  (:require [ants.worker.board-playback :as playback]
            [ants.worker.board-sparklines :as spark]
            [ants.worker.board-tutorial :as tutorial]
            [ants.worker.board-ui :as board]
            [clojure.string :as str]))

(def ^:private policy-actions
  "The feed's policy order (futon2/board world/action-order)."
  ["exploit" "explore" "follow" "return"])

;; What each plotted number is, as board-sparklines/extract computes it.
(def ^:private plot-titles
  {"Q(s)" "Q(s): belief in the most likely state"
   "β" "β: policy precision"
   "a" "a: total added to the likelihood counts this round"
   "c" "c: total of the preference counts"
   "d" "d: total of the initial-state counts"
   "e" "e: total of the habit counts"
   "G" "G"
   "Q(π)" "Q(π)"})

(def ^:private policy-palette ["#963e18" "#3e503b" "#2d5f8a" "#8a6d2d"])

(def ^:private ant-palette ["#963e18" "#3e503b" "#2d5f8a" "#8a6d2d" "#7a3e6e" "#4d6e2d"])

(defn- policy-quantity? [quantity]
  (contains? #{"G" "Q(π)"} quantity))

(defn- runs
  "The contiguous runs of non-gap values in a series, in order."
  [series]
  (->> series
       (partition-by #(some? (:value %)))
       (filter #(some? (:value (first %))))))

(defn- svg-el
  "An SVG-namespaced element with ATTRS (keywords or strings) set."
  [tag attrs & [text]]
  (let [el (.createElementNS js/document "http://www.w3.org/2000/svg" tag)]
    (doseq [[k v] attrs]
      (.setAttribute el (name k) (str v)))
    (when (some? text) (set! (.-textContent el) text))
    el))

(def ^:private skeleton
  (str "<header><h1>Six ants</h1><a class=\"notebook\">Alice on two tiles</a></header>"
       "<p class=\"rules\">The Clojure engine <span class=\"engine\"></span> on the server computes"
       " each ant’s choice in a checked trial. All ants sense the board at round start, before"
       " any new marks. The world applies moves in roster order, moves explorers along their"
       " heading, marks loaded returns and fades marks each round.</p>"
       "<form class=\"run controls\">"
       "<label>Seed <input class=\"seed\" type=\"number\" step=\"1\" required></label>"
       "<button class=\"new-run\" type=\"submit\" disabled>New run</button>"
       "<span class=\"current-seed\"></span></form>"
       "<p class=\"run-message\" role=\"status\" hidden></p>"
       "<div class=\"controls\">"
       "<button class=\"back\" aria-label=\"Previous round\" aria-keyshortcuts=\"ArrowLeft\" disabled>←</button>"
       "<span class=\"round\">Round —</span>"
       "<button class=\"next\" aria-label=\"Next round\" aria-keyshortcuts=\"ArrowRight\" disabled>→</button>"
       "<button class=\"play\" disabled>Play</button>"
       "<span class=\"progress\" role=\"status\">The ants are computing their first round.</span></div>"
       "<p class=\"timing\" hidden></p>"
       "<p class=\"failures\" role=\"status\" hidden></p>"
       "<div class=\"field\">"
       "<section aria-label=\"Board\">"
       "<p class=\"status\" role=\"status\"></p>"
       "<div class=\"board\" role=\"group\" aria-label=\"Ant positions\" hidden></div></section>"
       "<section class=\"decision\" hidden>"
       "<div class=\"worker-heading\"><h2 class=\"worker-name\"></h2><span class=\"worker-time\"></span></div>"
       "<p class=\"cue\"></p><p class=\"outcome\"></p>"
       "<div class=\"variables\"></div>"
       "<div class=\"plot\" hidden></div>"
       "<div class=\"scores\"><p class=\"source\"></p>"
       "<table><thead><tr><th>Policy</th><th>G</th><th>Posterior</th></tr></thead>"
       "<tbody class=\"policies\"></tbody></table><p class=\"precision\"></p></div>"
       "<h3>Checks</h3><dl class=\"checks\"></dl></section></div>"))

(defn- node [parent tag class text]
  (let [el (.createElement js/document tag)]
    (when class (set! (.-className el) class))
    (when (some? text) (set! (.-textContent el) text))
    (.appendChild parent el)
    el))

(defn- failure [{:keys [name status reason]}]
  (str name " · " status " · " reason))

(defn- seconds [ms] (str (.toFixed (/ ms 1000) 1) " s"))

(defn ^:export mount
  "Mount the live board inside ROOT, fetching rounds from BASE + \"board/rounds\".
  Dispatches \"ants:turn\" (detail {seed, round, name, variables}) when the shown
  ant or round changes, and \"ants:variable\" (detail {key}) when a variable
  label is clicked; a host may preventDefault the click to stop navigation."
  [root base]
  (.add (.-classList root) "ants-board")
  (set! (.-innerHTML root) skeleton)
  (let [el (fn [class] (.querySelector root (str "." class)))
        state (atom {:feed {} :index 0 :playing true})
        timer (atom nil)
        plot (atom nil)
        draw! (board/mount! (el "board") (el "status"))
        text! (fn [class text] (set! (.-textContent (el class)) text))
        hide! (fn [class hidden] (set! (.-hidden (el class)) hidden))
        disable! (fn [class disabled] (set! (.-disabled (el class)) disabled))
        current (fn [] (get-in @state [:feed :rounds (:index @state)]))
        rounded (fn [] (get-in @state [:feed :rounded] 6))
        number (fn [x] (.toFixed (double x) (rounded)))
        var-link (fn [label]
                   (let [id (some (fn [[l i]] (when (= l label) i)) tutorial/variable-links)
                         a (.createElement js/document "a")]
                     (set! (.-href a) (str tutorial/supplement-url "#" id))
                     (set! (.-textContent a) label)
                     (set! (.-className a) "var-link")
                     (.addEventListener a "click"
                       (fn [event]
                         (when-not (.dispatchEvent root
                                     (js/CustomEvent. "ants:variable"
                                       #js {:detail #js {:key id}
                                            :bubbles true :cancelable true}))
                           (.preventDefault event))))
                     a))
        heading! (fn [parent label]
                   (let [h (node parent "h4" nil nil)]
                     (.appendChild h (var-link label))
                     h))
        dist! (fn [parent rows] ; [{:name :value}]
                (let [table (node parent "table" "dist" nil)]
                  (doseq [{:keys [name value]} rows]
                    (let [row (node table "tr" nil nil)]
                      (node row "th" nil name)
                      (node row "td" nil (number value))))))
        changed! (fn [parent {:keys [before after]}]
                   (let [pairs (filter (fn [[b a]] (not= (:value b) (:value a)))
                                       (map vector before after))]
                     (if (seq pairs)
                       (let [list (node parent "ul" "changed" nil)]
                         (doseq [[b a] pairs]
                           (node list "li" nil
                                 (str (:name b) ": " (number (:value b)) " → " (number (:value a))))))
                       (node parent "p" "unchanged" "Unchanged this turn."))))
        rates! (fn [parent label rates]
                 (let [line (node parent "p" "rates" nil)]
                   (.appendChild line (var-link label))
                   (.appendChild line (.createTextNode js/document ": "))
                   (doseq [[letter value] rates]
                     (node line "span" "rate" (str letter " " (number value))))))
        shown (fn [] (vec (take (inc (:index @state)) (get-in @state [:feed :rounds]))))
        chosen (fn [rounds name]
                 (get-in (first (filter #(= name (:name %)) (:workers (peek rounds))))
                         [:variables :u]))
        chart (fn [lines {:keys [w h px py marker axes]}]
                (let [series-list (map :series lines)
                      [lo hi] (or (spark/extent series-list) [0 1])
                      span (max 1.0e-9 (- hi lo))
                      rounds-seen (mapcat #(map :round %) series-list)
                      r0 (reduce min rounds-seen)
                      r1 (reduce max rounds-seen)
                      rspan (max 1 (- r1 r0))
                      x (fn [round] (+ px (* (- w (* 2 px)) (/ (- round r0) rspan))))
                      y (fn [v] (+ py (* (- h (* 2 py)) (- 1 (/ (- v lo) span)))))
                      root (svg-el "svg" {:viewBox (str "0 0 " w " " h)
                                          :width w :height h :class "sparkline"})]
                  (when axes
                    (.appendChild root (svg-el "line" {:x1 px :x2 px :y1 py :y2 (- h py) :class "axis"}))
                    (.appendChild root (svg-el "line" {:x1 px :x2 (- w px) :y1 (- h py) :y2 (- h py) :class "axis"}))
                    (doseq [[tx ty text anchor] [[px (- py 8) (number hi) "start"]
                                                 [px (- h py) (number lo) "start"]
                                                 [px (- h 6) (str "Round " r0) "start"]
                                                 [(- w px) (- h 6) (str "Round " r1) "end"]]]
                      (.appendChild root (svg-el "text" {:x tx :y ty :text-anchor anchor} text))))
                  (doseq [{:keys [series color width]} lines]
                    (doseq [run (runs series)]
                      (if (= 1 (count run))
                        (let [{:keys [round value]} (first run)]
                          (.appendChild root (svg-el "circle" {:cx (x round) :cy (y value)
                                                               :r 1.8 :fill color})))
                        (.appendChild root (svg-el "polyline"
                                                   {:points (str/join " " (map (fn [{:keys [round value]}]
                                                                                 (str (x round) "," (y value)))
                                                                               run))
                                                    :fill "none" :stroke color
                                                    :stroke-width width})))))
                  (when (and marker (<= r0 marker r1))
                    (.appendChild root (svg-el "line" {:x1 (x marker) :x2 (x marker)
                                                       :y1 0 :y2 h :class "marker"})))
                  root))
        render-plot! (fn render-plot! []
                       (let [container (el "plot")]
                         (if-let [{:keys [quantity name scope]} @plot]
                           (let [rounds (shown)
                                 policy? (policy-quantity? quantity)
                                 roster (get-in @state [:feed :roster])
                                 lines (if policy?
                                         (if (= scope :all)
                                           ;; One policy on one axis: the selected ant's choice,
                                           ;; drawn for every ant, so the lines are comparable.
                                           (let [action (chosen rounds name)]
                                             (mapv (fn [ant color]
                                                     {:series (spark/series [quantity action] rounds ant)
                                                      :color color :width 1.2 :label ant})
                                                   roster ant-palette))
                                           (mapv (fn [action color]
                                                   {:series (spark/series [quantity action] rounds name)
                                                    :color color
                                                    :width (if (= action (chosen rounds name)) 2.2 1.0)
                                                    :label action})
                                                 policy-actions policy-palette))
                                         (if (= scope :all)
                                           (mapv (fn [ant color]
                                                   {:series (spark/series quantity rounds ant)
                                                    :color color :width 1.2 :label ant})
                                                 roster ant-palette)
                                           [{:series (spark/series quantity rounds name)
                                             :color "#3e503b" :width 2.0
                                             :label (str name " · " quantity)}]))]
                             (.replaceChildren container)
                             (hide! "plot" false)
                             (let [head (node container "div" "plot-head" nil)]
                               (node head "h3" nil
                                     (str (get plot-titles quantity quantity)
                                          (cond policy?
                                                (if (= scope :all)
                                                  (str " of " (or (chosen rounds name) "no choice")
                                                       " · all six ants")
                                                  " by policy")
                                                (= scope :all) " · all six ants"
                                                :else "")))
                               (let [toggle (node head "button" "plot-toggle"
                                                  (if (= scope :all) "This ant" "All six ants"))]
                                 (.addEventListener toggle "click"
                                   (fn []
                                     (swap! plot update :scope #(if (= % :all) :one :all))
                                     (render-plot!))))
                               (let [close (node head "button" "plot-close" "×")]
                                 (.setAttribute close "aria-label" "Close plot")
                                 (.addEventListener close "click"
                                   (fn [] (reset! plot nil) (render-plot!)))))
                             (.appendChild container
                                           (chart lines {:w 480 :h 160 :px 34 :py 18
                                                         :axes true :marker (:revision (current))}))
                             (let [legend (node container "p" "plot-legend" nil)]
                               (doseq [{:keys [label color]} lines]
                                 (let [key (node legend "span" "plot-key" label)]
                                   (set! (.. key -style -color) color)))))
                           (hide! "plot" true))))
        sparkline! (fn [quantity name]
                     (let [rounds (shown)
                           lines (if (policy-quantity? quantity)
                                   (mapv (fn [action color]
                                           {:series (spark/series [quantity action] rounds name)
                                            :color color
                                            :width (if (= action (chosen rounds name)) 1.8 0.8)})
                                         policy-actions policy-palette)
                                   [{:series (spark/series quantity rounds name)
                                     :color "#3e503b" :width 1.1}])
                           el (chart lines {:w 80 :h 18 :px 3 :py 3
                                            :marker (:revision (current))})]
                       (.addEventListener el "click"
                         (fn []
                           (reset! plot {:quantity quantity :name name :scope :one})
                           (render-plot!)))
                       el))
        variables! (fn [parent {:keys [variables] :as worker}]
                     (.replaceChildren parent)
                     (node parent "p" "explain" (tutorial/explain variables (rounded)))
                     (let [grid (node parent "div" "var-grid" nil)
                           section (fn [title]
                                     (let [s (node grid "section" "var-section" nil)]
                                       (node s "h3" nil title)
                                       s))
                           sensed (section "What it sensed")
                           belief (section "What it believes")
                           priors (section "What it prefers and its priors")
                           learning (section "What it learned")]
                       (heading! sensed "o")
                       (node sensed "p" nil (str (get-in variables [:o :name]) "."))
                       (heading! sensed "A")
                       (dist! sensed (:A variables))
                       (let [h (heading! belief "Q(s)")]
                         (.appendChild h (sparkline! "Q(s)" (:name worker))))
                       (dist! belief (get variables (keyword "Q(s)")))
                       (doseq [label ["C" "D" "E"]]
                         (heading! priors label)
                         (dist! priors (get variables (keyword label))))
                       (let [h (heading! learning "a")]
                         (.appendChild h (sparkline! "a" (:name worker))))
                       (let [cells (get-in variables [:a :changed])]
                         (if (seq cells)
                           (let [list (node learning "ul" "changed" nil)]
                             (doseq [{:keys [state cue before after]} cells]
                               (node list "li" nil
                                     (str state " · " cue ": " (number before) " → " (number after)))))
                           (node learning "p" "unchanged" "No counts changed this turn.")))
                       (doseq [label ["c" "d" "e"]]
                         (let [h (heading! learning label)]
                           (.appendChild h (sparkline! label (:name worker))))
                         (changed! learning (get variables (keyword label))))
                       (rates! learning "η" (:η variables))
                       (rates! learning "ω" (:ω variables)))
                     (let [precision (node parent "p" "beta" nil)]
                       (.appendChild precision (var-link "β"))
                       (.appendChild precision (.createTextNode js/document (str " " (number (:β variables)) " · ")))
                       (.appendChild precision (var-link "γ"))
                       (.appendChild precision (.createTextNode js/document (str " " (number (:γ variables)))))
                       (.appendChild precision (sparkline! "β" (:name worker))))
                     (let [table (node parent "table" "vars" nil)
                           head (node table "tr" nil nil)]
                       (.appendChild head (var-link "u"))
                       (doseq [label ["F" "G" "G.risk" "G.ambiguity" "G.novelty" "Q(π)"]]
                         (.appendChild head (var-link label))
                         (when (policy-quantity? label)
                           (.appendChild head (sparkline! label (:name worker)))))
                       (doseq [policy (:policies variables)]
                         (let [row (node table "tr" nil nil)
                               chosen? (= (:action policy) (:u variables))]
                           (when chosen? (.setAttribute row "aria-current" "true"))
                           (node row "th" nil (str (:action policy) (when chosen? " ✓")))
                           (doseq [k [:F :G (keyword "G.risk") (keyword "G.ambiguity")
                                      (keyword "G.novelty") (keyword "Q(π)")]]
                             (node row "td" nil (number (get policy k))))))))
        decision! (fn [{:keys [name cue cue-changed action status policies policy-source checks ms] :as worker}
                       revision]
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
                    (if (:variables worker)
                      (do (hide! "scores" true)
                          (hide! "variables" false)
                          (variables! (el "variables") worker))
                      (do (hide! "variables" true)
                          (.replaceChildren (el "variables"))
                          (hide! "scores" (nil? policies))
                          (text! "source" (if (= policy-source "enclosure-midpoints")
                                            "Midpoints of intervals. No action was enacted."
                                            "Scores from the trial record."))
                          (text! "precision" (str "Lower G is better. Values rounded to "
                                                  (rounded) " decimal places."))
                          (let [body (el "policies")]
                            (.replaceChildren body)
                            (doseq [{policy :action :keys [G posterior]} policies]
                              (let [row (node body "tr" nil nil)
                                    chosen? (= policy action)]
                                (when chosen? (.setAttribute row "aria-current" "true"))
                                (node row "th" nil (str policy (when chosen? " ✓")))
                                (node row "td" nil (number G))
                                (node row "td" nil (number posterior)))))))
                    (let [list (el "checks")]
                      (.replaceChildren list)
                      (doseq [[key label] [[:record "Record"] [:counts "Counts"] [:completion "Completion"] [:seam "Seam"]]]
                        (node list "dt" nil label)
                        (node list "dd" nil (or (get checks key) (if (and (= key :seam) (= revision 1))
                                                                   "First turn" "Not checked")))))
                    (render-plot!))]
    (.setAttribute (el "notebook") "href" (if (str/blank? base) "./" base))
    (letfn [(timing! []
              (when-let [{:keys [computed-at compute-ms revision workers]} (current)]
                (let [age (max 0 (quot (- (js/Date.now) (js/Date.parse computed-at)) 1000))]
                  (text! "timing" (str "Computed on the server at " (subs computed-at 11 19) " UTC, "
                                       age " s ago, in " (seconds compute-ms) " (" (playback/trial-count workers) ") · "
                                       (playback/round-state (:feed @state) revision (:playing @state))))
                  (hide! "timing" false))))
            (render-round! []
              (when-let [{:keys [revision frame workers]} (current)]
                (let [failures (remove #(= "ok" (:status %)) workers)]
                  (text! "round" (str "Round " revision))
                  (text! "failures" (str/join " · " (map failure failures)))
                  (hide! "failures" (empty? failures))
                  (draw! frame))))
            (at-end? [] (>= (inc (:index @state)) (count (:rounds (:feed @state)))))
            (controls! []
              (let [{:keys [feed index playing error pending]} @state
                    {:keys [computed cap done stop-reason engine seed]} feed
                    finished (and (at-end?) (playback/finished? feed))]
                (disable! "new-run" pending)
                (text! "current-seed" (when (some? seed) (str "Current seed " seed)))
                (disable! "back" (zero? index))
                (disable! "next" (at-end?))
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
            (clear-board! []
              (draw! nil)
              (text! "status" "")
              (hide! "decision" true)
              (hide! "failures" true)
              (hide! "timing" true)
              (text! "round" "Round —"))
            (refuse! [message]
              (reset! state {:feed {} :index 0 :playing false :error message})
              (clear-board!)
              (text! "round" "Refused")
              (controls!))
            (message! [text]
              (text! "run-message" text)
              (hide! "run-message" (nil? text)))
            (receive! [requested new? status body]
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
                      (when (empty? previous) (set! (.-value (el "seed")) (:seed feed)))
                      (swap! state assoc :feed feed :pending false :last-response (js/performance.now)
                             :index index :follow follow :error nil :playing (or new? (:playing @state)))
                      (when (or new? (empty? (:rounds previous)) (and follow (seq (:rounds page))))
                        (render-round!))
                      (schedule!))
                    (refuse! "Invalid board reply."))

                  :else (refuse! "Invalid board reply."))))
            (fetch! [seed new?]
              (let [from (if new? 1 (inc (count (get-in @state [:feed :rounds]))))
                    url (str base "board/rounds?" (when (some? seed) (str "seed=" seed "&")) "from=" from)]
                (swap! state assoc :pending true)
                (disable! "new-run" true)
                (-> (js/fetch url #js {:cache "no-store"})
                    (.then (fn [response]
                             (let [status (.-status response)]
                               (if (or (= status 200) (= status 409))
                                 (.then (.json response) #(receive! seed new? status %))
                                 (throw (js/Error. "Could not read rounds."))))))
                    (.catch #(refuse! "Could not read the board feed.")))))
            (new-run! [event]
              (.preventDefault event)
              (let [seed (.-valueAsNumber (el "seed"))]
                (when (and (not (:pending @state)) (playback/valid-seed? seed))
                  (js/clearTimeout @timer)
                  (message! nil)
                  (fetch! seed true))))
            (step! [delta]
              (let [next-index (+ (:index @state) delta)]
                (when (get-in @state [:feed :rounds next-index])
                  (swap! state assoc :index next-index)
                  (render-round!)))
              (schedule!))
            (schedule! []
              (js/clearTimeout @timer)
              (let [{:keys [playing pending feed last-response follow]} @state]
                (when (and (at-end?) (playback/finished? feed))
                  (swap! state assoc :playing false))
                (controls!)
                (when (and playing (not pending))
                  (cond
                    (not (at-end?)) (reset! timer (js/setTimeout #(step! 1) 2400))
                    (not (playback/finished? feed))
                    (let [wait (if (> (:computed feed) (count (:rounds feed)))
                                 0 (max 0 (js/Math.ceil (- (if follow 700 5000)
                                                           (- (js/performance.now) last-response)))))]
                      (reset! timer (js/setTimeout #(fetch! (:seed feed) false) wait)))))))
            (manual! [delta]
              ;; A key at the frontier must not cancel the poll for a missing round.
              (when (get-in @state [:feed :rounds (+ (:index @state) delta)])
                (swap! state assoc :playing false :follow false)
                (step! delta)))]
      (.addEventListener (el "board") "board-select"
        (fn [event]
          (let [name (.. event -detail -name)
                {:keys [workers revision]} (current)
                worker (first (filter #(= name (:name %)) workers))]
            (when worker
              (decision! worker revision)
              (.dispatchEvent root
                (js/CustomEvent. "ants:turn"
                  #js {:detail #js {:seed (:seed (:feed @state))
                                    :round revision
                                    :name name
                                    :variables (clj->js (:variables worker))}
                       :bubbles true}))))))
      (.addEventListener (el "back") "click" #(manual! -1))
      (.addEventListener (el "next") "click" #(manual! 1))
      (.addEventListener (el "play") "click" #(do (message! nil) (swap! state update :playing not) (schedule!)))
      (.addEventListener (el "run") "submit" new-run!)
      (set! (.-min (el "seed")) "0")
      (set! (.-max (el "seed")) (str playback/max-seed))
      (.addEventListener js/document "keydown"
        (fn [event]
          ;; Keys belong to the board only while focus is inside its root.
          (when (and (.contains root (.-target event))
                     (not= (.-target event) (el "seed")))
            (case (.-key event)
              "ArrowLeft" (manual! -1)
              "ArrowRight" (manual! 1)
              nil))))
      (js/setInterval timing! 1000)
      (fetch! nil false))))
