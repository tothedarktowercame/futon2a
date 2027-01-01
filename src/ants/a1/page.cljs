(ns ants.a1.page
  "Alice's checked two-level timeline. Mount explicitly in a host element."
  (:require [ants.a1.compare :as compare]
            [ants.a1.plots :as plots]
            [ants.worker.board-playback :as playback]
            [ants.worker.board-tutorial :as tutorial]
            [clojure.string :as str]))

(def ^:private words
  {"above-empty" "Above ground, empty-jawed"
   "above-carrying" "Above ground, carrying"
   "below-empty" "Below ground, empty-jawed"
   "below-carrying" "Below ground, carrying"
   "picked-up" "Picked up a crumb" "deposited" "Deposited a crumb"
   "inspected" "Inspected the surroundings" "already-carrying" "Already carrying a crumb"
   "empty-jaws" "No crumb to deposit" "empty-patch" "The patch was empty"
   "forage" "Went to the patch" "tend" "Went to the nursery"
   "records" "Trial records" "down" "Priors passed down" "up" "Estimates passed up"
   "prefixes" "Observation and action order" "world" "World replay" "chains" "Count carry"})

(def ^:private links (into {} tutorial/variable-links))
(def ^:private metrics ["F" "G" "G.risk" "G.ambiguity" "G.novelty" "G.information" "Q(π)"])

(def ^:private scene
  "<svg viewBox='0 0 480 222' role='img' aria-label='The patch and the nursery'>
        <rect width='480' height='222' fill='#e7f1e7'/>
        <circle cx='410' cy='36' r='21' fill='#f2d694'/>
        <path d='M0 72 Q70 64 155 73 T320 69 T480 72 V222 H0Z' fill='#a76847'/>
        <path d='M0 95 Q110 85 185 102 T480 90 V222 H0Z' fill='#87513d'/>
        <path d='M0 153 Q95 140 220 165 T480 146 V222 H0Z' fill='#694238'/>
        <path d='M0 72 Q70 64 155 73 T320 69 T480 72' stroke='#508252' stroke-width='8' fill='none'/>
        <path d='M258 71 C276 101 211 116 261 153' stroke='#f3dfb9' stroke-width='31' fill='none'/>
        <path d='M177 173 C177 123 339 116 359 154 Q379 206 290 207 Q178 211 177 173' fill='#f3dfb9'/>
        <g fill='#689255' stroke='#375f43' stroke-width='2'>
          <path d='M64 68 Q45 43 23 48 Q32 66 64 68 M64 68 Q62 19 84 19 Q91 46 64 68 M64 68 Q86 42 109 45 Q96 68 64 68'/>
          <path d='M353 68 Q336 42 315 39 Q319 58 353 68 M353 68 Q354 24 375 31 Q372 52 353 68'/>
        </g>
        <g fill='#df9d42' stroke='#794025' stroke-width='1.5'>
          <path d='M103 65 l9 -10 12 3 2 9Z M133 66 l4 -9 12 -2 5 10Z M157 66 l6 -6 9 2 2 4Z'/>
          <path class='stored-crumb' d='M306 185 l8 -9 11 3 1 7Z M327 186 l6 -7 8 2 2 5Z'/>
        </g>
        <g class='alice' stroke='#302722' stroke-width='2.5' stroke-linecap='round' fill='#302722'>
          <path d='M0 0 l-7 -10 -10 -4 M0 0 l1 -12 7 -5 M0 0 l11 -8 8 1 M0 0 l-9 10 -9 3 M0 0 l2 11 8 5 M0 0 l12 6 6 7 M16 -2 l10 -9 5 -1 M16 0 l11 -3 5 3' fill='none'/>
          <ellipse cx='-13' cy='0' rx='11' ry='8'/><ellipse rx='7' ry='6'/><circle cx='14' r='7'/>
          <circle cx='16' cy='-2' r='1' fill='white' stroke='none'/>
          <path class='carried-crumb' d='M21 -5 l7 -7 8 3 1 9 -9 3Z' fill='#f2b34e' stroke='#74431f' stroke-width='1.5'/>
        </g>
       </svg>")

(def ^:private skeleton
  (str "<header><h1>Alice above and below ground</h1>
          <form class='seed-form'><label>Seed <input class='seed' type='number' required min='0' max='9999' step='1'></label>
          <button type='submit' class='new-run'>New run</button></form>
          <button type='button' class='settings-toggle' aria-expanded='false'>Settings</button>
        </header>
        <p class='active-model'></p>
        <p class='draft-status' role='status'></p>
        <p role='status' class='progress'>Waiting for the first round…</p>
        <section class='settings' aria-label='Settings' hidden>
          <div class='settings-tools'><button type='button' class='defaults'>Defaults</button>
            <p class='setting-note' role='status'></p></div>
          <div class='settings-grid'></div>
        </section>
        <p class='notice'>The server computes and checks each round while you watch.</p>
        <section class='failure' hidden></section>
        <section class='playback' hidden>
          <div class='controls'>
            <button type='button' class='previous-round'>Previous round</button>
            <button type='button' class='next-round'>Next round</button>
            <button type='button' class='previous-step'>Previous step</button>
            <button type='button' class='next-step'>Next step</button>
            <button type='button' class='play'>Play</button>
          </div>
          <p class='timing'></p>
          <nav class='timeline' aria-label='Observations in this round'></nav>
        </section>
        <section class='reading' hidden>
          <div class='overview'>
            <figure class='world'>" scene "
              <figcaption><span class='patch'></span><span class='nursery'></span><strong class='where'></strong></figcaption>
            </figure>
            <div class='observation'></div>
          </div>
          <div class='beliefs'></div>
          <section class='scores'></section>
          <section class='learning'></section>
          <section class='model'></section>
          <div class='audit'><section class='events'></section><section class='checks'></section></div>
        </section>
        <section class='comparison' hidden></section>
        <details class='over-time' open hidden><summary>Over time</summary></details>"))

(defn- node [parent tag class text]
  (let [el (.createElement js/document tag)]
    (when class (set! (.-className el) class))
    (when (some? text) (set! (.-textContent el) text))
    (.appendChild parent el)
    el))

(defn- link! [root parent label]
  (let [id (get links label label)
        a (node parent "a" "var-link" (if (= id "β0") "β₀" label))]
    (set! (.-href a) (str tutorial/supplement-url "#" id))
    (.addEventListener a "click"
      (fn [event]
        (when-not (.dispatchEvent root
                    (js/CustomEvent. "ants:variable"
                      #js {:detail #js {:key id} :bubbles true :cancelable true}))
          (.preventDefault event))))
    a))

(defn- run-url [base seed {:keys [draft run rows]}]
  (let [params (js/URLSearchParams.)]
    (if (some? seed)
      (do (.set params "seed" (str seed))
          (when draft (.set params (:key draft) (:actual draft))))
      (when run
        (.set params "run" run)
        (.set params "from" (str (or (:round (peek rows)) 0)))))
    (str base "a1/rounds" (when (seq (.toString params)) (str "?" (.toString params))))))

(defn- model-name [{:keys [active entries]}]
  (let [{:keys [key default actual]} active
        label (some #(when (= key (:key %)) (:label %)) entries)]
    (if active (str "Changed model: " (or label key) " " default " → " actual)
        "Default model")))

(defn- model-label [{:keys [seed engine submitting] :as state}]
  (when (some? seed)
    (str (when submitting "Replaced · ") (model-name state)
         " · Seed " seed (when engine (str " · Engine " engine)))))

(defn- sync-settings! [el {:keys [entries draft active] :as state}]
  (set! (.-textContent (el "active-model")) (model-label state))
  (set! (.-textContent (el "draft-status")) (if (= draft active) "" "Draft not yet run"))
  (doseq [{:keys [key default positions]} entries]
    (let [card (.querySelector (el "settings-grid") (str "[data-key='" key "']"))
          input (.querySelector card "input")
          value (if (= key (:key draft)) (:actual draft) default)]
      (set! (.-value input) (str (.indexOf positions value)))
      (.setAttribute input "aria-valuetext" value)
      (set! (.-textContent (.querySelector card "output")) value)
      (.setAttribute card "data-changed" (str (not= value default))))))

(defn- settings! [root el state entries]
  (let [change! (fn [draft]
                  (let [old (:draft @state)]
                    (set! (.-textContent (el "setting-note"))
                          (if (and old draft (not= (:key old) (:key draft)))
                            "One setting at a time for now. The previous setting is back at its default."
                            ""))
                    (doseq [error (.querySelectorAll (el "settings-grid") ".setting-error")]
                      (set! (.-textContent error) ""))
                    (sync-settings! el (swap! state assoc :draft draft :edited? true))))]
    (doseq [{:keys [key id label default positions sentence]} entries]
      (let [card (node (el "settings-grid") "section" "setting" nil)
            title (node card "h3" nil nil)
            line (node card "div" "setting-line" nil)
            track (node line "div" "setting-track" nil)
            input (node track "input" "setting-range" nil)
            marker (node track "p" "setting-default" (str "Default " default))]
        (.setAttribute card "data-key" key)
        (link! root title id)
        (node title "span" nil (str " " label))
        (set! (.-type input) "range")
        (set! (.-min input) "0")
        (set! (.-max input) (str (dec (count positions))))
        (set! (.-step input) "1")
        (.setAttribute input "aria-label" label)
        (node line "output" nil nil)
        (set! (.. marker -style -textAlign)
              (cond (= default (first positions)) "left"
                    (= default (peek positions)) "right"
                    :else "center"))
        (node card "p" "setting-explanation" sentence)
        (.setAttribute (node card "p" "setting-error" nil) "role" "alert")
        (.addEventListener input "input"
          (fn [_]
            (let [actual (nth positions (.-valueAsNumber input))]
              (change! (when (not= actual default) {:key key :default default :actual actual})))))))
    (.addEventListener (el "defaults") "click" #(change! nil))
    (sync-settings! el (swap! state assoc :entries entries))))

(defn- heading! [root parent label description]
  (let [h (node parent "h3" nil nil)]
    (link! root h label)
    (node h "span" nil (str " " description))))

(defn- number! [parent {:keys [value exact lo hi]}]
  (let [out (node parent "span" "number" (.toFixed value 3))]
    (set! (.-title out) (or exact (str lo " to " hi)))))

(defn- table! [parent class headings]
  (let [table (node parent "table" class nil)
        row (node (node table "thead" nil nil) "tr" nil nil)]
    (doseq [label headings]
      (let [th (node row "th" nil label)] (set! (.-scope th) "col")))
    (node table "tbody" nil nil)))

(defn- distribution! [parent rows]
  (let [body (node (node parent "table" "distribution" nil) "tbody" nil nil)]
    (doseq [{:keys [name] :as value} rows]
      (let [row (node body "tr" nil nil)]
        (node row "th" "cue-name" (get words name name))
        (number! (node row "td" nil nil) value)))))

(defn- world-at [row index]
  ;; Replay only the physical changes that preceded this observation.
  (let [n (count (keep #(get-in % [:variables :u]) (take index (:steps row))))]
    (reduce (fn [world {:keys [to pickup deposit]}]
              (cond-> (assoc world :position to)
                pickup (-> (assoc :carrying true) (update :stock dec))
                deposit (-> (assoc :carrying false) (update :store inc))))
            (:before row) (take n (:events row)))))

(defn- world! [el row index]
  (let [{:keys [position carrying stock store]} (world-at row index)
        above? (= "above" position)
        location (str position (if carrying "-carrying" "-empty"))]
    (.setAttribute (el "alice") "transform" (if above? "translate(201 55)" "translate(252 168)"))
    (.setAttribute (el "world") "data-carrying" (str carrying))
    (.setAttribute (el "world") "data-stocked" (str (pos? store)))
    (set! (.-textContent (el "patch")) (str "Patch · " stock " crumbs"))
    (set! (.-textContent (el "nursery")) (str "Nursery · " store " stored"))
    (set! (.-textContent (el "where")) (str "Alice · " (words location)))))

(defn- step-name [{:keys [level run t]}]
  (if (= level "lower") (str "Lower " run " · " t) (str "Upper · " t)))

(defn- observation! [root parent {:keys [level run t variables]}]
  (let [{:keys [o u β γ stop]} variables
        local? (= level "lower")
        title (if local? (str "Lower run " run " · Reading " t) (str "Upper · Reading " t))]
    (node parent "h2" nil title)
    (let [line (node parent "p" "cue" nil)]
      (if local?
        (do (link! root line "o")
            (node line "span" nil (str " " (words (:name o)))))
        (do (link! root line "X")
            (node line "span" nil (str " Estimate from lower run " t)))))
    (when u
      (let [line (node parent "p" "choice" nil)]
        (link! root line "u")
        (node line "strong" nil (str " " (str/capitalize u)))))
    (when stop
      (let [line (node parent "p" "stop" nil)]
        (link! root line "stop")
        (node line "span" nil " Opening uncertainty ")
        (number! line (:value stop))
        (node line "span" nil " · Bound ")
        (number! line (:bound stop))
        (node parent "p" nil (case (:reason stop)
                               "stopped-by-test" "The uncertainty test passed. The lower run stopped."
                               "stopped-at-horizon" "The lower run reached its horizon."
                               "The lower run continues."))))
    (let [line (node parent "p" "precision" nil)]
      (link! root line "β") (number! line β)
      (link! root line "γ") (number! line γ))))

(defn- beliefs! [root parent {:keys [variables t]}]
  (let [down (:D.down variables)
        source (:source down)
        panels (if down
                 [["D.down" (if (= "D" (:field source)) "From upper D"
                                (str "From upper prediction " (:t source)))
                   (:prior down)]]
                 [["X" (str "Estimate from lower run " t) (:X variables)]
                  ["ξ" "Soft likelihood" (:ξ variables)]])]
    (doseq [[key title values] (conj panels
                                     ["Q(s)" "Current belief" (get variables (keyword "Q(s)"))]
                                     ["Q(s).smoothed" "Smoothed belief" (get variables (keyword "Q(s).smoothed"))])]
      (let [section (node parent "section" nil nil)]
        (heading! root section key title)
        (distribution! section values)))))

(defn- scores! [root parent {:keys [t variables]}]
  (node parent "h2" nil "Policies")
  (let [scroll (node parent "div" "policy-scroll" nil)
        table (node scroll "table" "policies" nil)
        head (node (node table "thead" nil nil) "tr" nil nil)
        body (node table "tbody" nil nil)]
    (node head "th" nil "Action sequence")
    (doseq [label metrics]
      (link! root (node head "th" nil nil) label))
    (doseq [{:keys [action] :as policy} (:policies variables)]
      (let [chosen? (plots/supports? t variables policy)
            row (node body "tr" (when chosen? "chosen") nil)
            cell (node row "th" nil action)]
        (when chosen? (node cell "span" "chosen-action" "Chosen action"))
        (doseq [key metrics]
          (let [td (node row "td" nil nil)]
            (.setAttribute td "data-label" key)
            (when-let [value (get policy (keyword key))]
              (number! td value))))))))

(defn- count-table! [parent before after]
  (let [body (table! parent "counts" ["Name" "Before" "After"])]
    (doseq [[b a] (map vector before after)]
      (let [row (node body "tr" nil nil)]
        (node row "th" "cue-name" (get words (:name b) (:name b)))
        (number! (node row "td" nil nil) b)
        (if (= (:exact b) (:exact a))
          (node row "td" nil "Unchanged")
          (number! (node row "td" nil nil) a))))))

(defn- learning! [root parent variables]
  (when-let [changes (:a variables)]
    (node parent "h2" nil "Learning at the stop")
    (let [grid (node parent "div" "learned" nil)
          cells (node grid "section" "cells" nil)]
      (heading! root cells "a" "Likelihood counts")
      (if (seq (:changed changes))
        (let [body (table! cells "counts" ["State" "Cue" "Before" "After"])]
          (doseq [{:keys [state cue before after before-exact after-exact]} (:changed changes)]
            (let [row (node body "tr" nil nil)]
              (node row "th" "cue-name" (words state))
              (node row "td" "cue-name" (words cue))
              (number! (node row "td" nil nil) {:value before :exact before-exact})
              (number! (node row "td" nil nil) {:value after :exact after-exact}))))
        (node cells "p" nil "Unchanged"))
      (doseq [[label title] [["c" "Preferences"] ["d" "Opening state"] ["e" "Habits"]]]
        (let [section (node grid "section" nil nil)
              {:keys [before after]} (get variables (keyword label))]
          (heading! root section label title)
          (count-table! section before after))))))

(defn- matrix! [parent rows]
  (let [grid (node parent "div" "matrix" nil)]
    (doseq [{:keys [state values]} rows]
      (let [section (node grid "section" nil nil)]
        (node section "h4" nil (words state))
        (distribution! section values)))))

(defn- model! [root parent variables]
  (let [details (node parent "details" nil nil)]
    (node details "summary" nil "Model inputs")
    (let [grid (node details "div" "inputs" nil)]
      (doseq [[label title] [["C" "Preferences"] ["D" "Opening belief"] ["E" "Habit weights"]]]
        (let [section (node grid "section" nil nil)]
          (heading! root section label title)
          (distribution! section (get variables (keyword label))))))
    (heading! root details "A" (if (:o variables) "Likelihood of this cue" "Likelihood by state"))
    (if (:o variables)
      (distribution! details (:A variables))
      (matrix! details (:A variables)))
    (heading! root details "B" "Transitions")
    (doseq [{:keys [action rows]} (:B variables)]
      (node details "h4" nil (str/capitalize action))
      (matrix! details rows))))

(defn- audit! [el row]
  (let [events (el "events") checks (el "checks")]
    (node events "h2" nil "Round events")
    (let [list (node events "ol" nil nil)]
      (doseq [{:keys [effect level turn step]} (:events row)]
        (node list "li" nil (str (step-name {:level level :run turn :t step}) " · " (words effect)))))
    (node checks "h2" nil "Checks")
    (let [list (node checks "ul" nil nil)]
      (doseq [[part {:keys [status reason]}] (get-in row [:check :parts])]
        (node list "li" nil (str (words (name part)) " · " (str/capitalize status)
                                 (when reason (str " · " (str/replace reason "-" " ")))))))))

(defn- turn! [root row step]
  (let [detail (merge (select-keys row [:seed :round :name])
                      (select-keys step [:level :run :t :variables]))]
    (.dispatchEvent root (js/CustomEvent. "ants:turn" #js {:detail (clj->js detail) :bubbles true}))))

(defn- seconds [ms] (str (.toFixed (/ ms 1000) 2) " s"))

(defn- timing [row]
  (let [{:keys [round check display]} (:timings row)]
    (str "Round " (:round row) " · " (:computed-at row)
         " · Computation " (seconds round) " · Checks " (seconds check)
         " · Display " (seconds display)
         (when-let [engine (:engine row)] (str " · Engine " engine)))))

(defn- failure! [panel reason row]
  (set! (.-textContent panel) "")
  (set! (.-hidden panel) (nil? reason))
  (when reason
    (node panel "h2" nil (str/capitalize (or (:status row) "Stopped")))
    (node panel "p" nil (str/replace reason "-" " "))
    (when (:check row)
      (let [list (node panel "ul" nil nil)]
        (doseq [[part {:keys [status reason]}] (get-in row [:check :parts])]
          (node list "li" nil (str (words (name part)) " · " status
                                   (when reason (str " · " (str/replace reason "-" " "))))))))))

(defn ^:export mount
  "Mount the checked timeline and draft controls in root."
  [root base]
  (.add (.-classList root) "ants-a1")
  (set! (.-innerHTML root) skeleton)
  (let [el #(.querySelector root (str "." %))
        state (atom {:rows [] :round 0 :step 0 :playing false})
        poll (atom nil)
        play (atom nil)
        plot-update (atom nil)
        comparison-key (atom nil)
        text! (fn [class text] (set! (.-textContent (el class)) text))
        hide! (fn [class hide] (set! (.-hidden (el class)) hide))
        disable! (fn [class disabled] (set! (.-disabled (el class)) disabled))
        current #(get-in @state [:rows (:round @state)])
        at-end? #(and (= (:round @state) (dec (count (:rows @state))))
                      (>= (:step @state) (dec (count (:steps (current))))))]
    (letfn [(controls! []
              (let [{:keys [round step rows playing pending]} @state]
                (disable! "previous-round" (zero? round))
                (disable! "next-round" (= round (dec (count rows))))
                (disable! "previous-step" (zero? step))
                (disable! "next-step" (>= step (dec (count (:steps (current))))))
                (disable! "play" (or (empty? rows) (and (at-end?) (not= "running" (:status @state)))))
                (disable! "new-run" pending)
                (when-let [button (el "run-default")] (set! (.-disabled button) (boolean pending)))
                (text! "play" (if playing "Pause" "Play"))))
            (comparison! []
              (let [{:keys [baseline engine active rows] :as current} @state
                    label (model-name current)
                    key [baseline engine active rows label]]
                (when (not= key @comparison-key)
                  (reset! comparison-key key)
                  (compare/render! (el "comparison") current label world-at #(link! root %1 %2)
                                   (fn [round step]
                                     (manual! round step)
                                     (.scrollIntoView (el "playback")))
                                   #(fetch! (:seed @state) nil) words))))
            (schedule! []
              (js/clearTimeout @play)
              (when (and (at-end?) (not= "running" (:status @state)))
                (swap! state assoc :playing false))
              (controls!)
              (when (and (:playing @state) (not (at-end?)))
                (reset! play (js/setTimeout
                              #(if (>= (:step @state) (dec (count (:steps (current)))))
                                 (show! (inc (:round @state)) 0)
                                 (show! (:round @state) (inc (:step @state))))
                              2200))))
            (manual! [round step]
              (swap! state assoc :playing false)
              (show! round step))
            (show! [round index]
              (swap! state assoc :round round :step index)
              (@plot-update (:rows @state) round index)
              (let [row (current) step (get-in row [:steps index])]
                (hide! "playback" (nil? row))
                (hide! "timeline" (nil? step))
                (hide! "reading" (nil? step))
                (text! "timeline" "")
                (doseq [class ["observation" "beliefs" "scores" "learning" "model" "events" "checks" "timing"]]
                  (text! class ""))
                (when step
                  (text! "timing" (timing row))
                  (doseq [[i item] (map-indexed vector (:steps row))]
                    (let [button (node (el "timeline") "button" (:level item) (step-name item))]
                      (set! (.-type button) "button")
                      (when (= index i) (.setAttribute button "aria-current" "step"))
                      (.addEventListener button "click" #(manual! round i))))
                  (world! el row index)
                  (observation! root (el "observation") step)
                  (beliefs! root (el "beliefs") step)
                  (scores! root (el "scores") step)
                  (learning! root (el "learning") (:variables step))
                  (model! root (el "model") (:variables step))
                  (audit! el row)
                  (turn! root row step))
                (schedule!)))
            (receive! [page submitted?]
              (let [{:keys [seed run rounds reason engine changed] status :state} page
                    old @state
                    replaced? (not= run (:run old))
                    held (if (or replaced? submitted?) [] (:rows old))
                    rows (into held (filter #(seq (:steps %)) rounds))
                    active (first changed)]
                (when replaced?
                  (swap! state assoc :rows [] :playing false)
                  (show! 0 0)
                  (set! (.-value (el "seed")) seed))
                (swap! state (fn [current]
                               (let [next (assoc current :seed seed :run run :engine engine :active active :rows rows
                                                 :draft (if (:edited? old) (:draft old) active)
                                                 :status status :pending false :submitting false)]
                                 (assoc next :baseline (compare/remember (:baseline old) next)))))
                (sync-settings! el @state)
                (comparison!)
                (failure! (el "failure") reason (peek rounds))
                (text! "progress" (str (count rows) " of " (:limit page) " rounds · "
                                       (case status
                                         "running" (if (seq rows) "Computing" "Waiting for the first round…")
                                         "complete" "Complete"
                                         "stopped" (str "Stopped · " (str/replace reason "-" " ")))))
                (cond
                  (and (= status "stopped") (seq rows))
                  (manual! (dec (count rows)) (dec (count (:steps (peek rows)))))
                  (or replaced? submitted?) (manual! 0 0)
                  (and (empty? (:rows old)) (seq rows)) (show! 0 0)
                  :else (do (@plot-update rows (:round old) (:step old)) (schedule!)))
                (when (= status "running")
                  (reset! poll (js/setTimeout #(fetch! nil nil) 1000)))))
            (refused! [{:keys [key reason]}]
              (swap! state assoc :pending false :submitting false)
              (sync-settings! el @state)
              (text! "progress" (:prior-progress @state))
              (let [card (some #(when (= key (.getAttribute % "data-key")) %)
                               (array-seq (.querySelectorAll (el "settings-grid") ".setting")))]
                (if card
                  (do (toggle-settings! true)
                      (set! (.-textContent (.querySelector card ".setting-error")) reason))
                  (text! "draft-status" reason)))
              (controls!)
              (when (= "running" (:status @state))
                (reset! poll (js/setTimeout #(fetch! nil nil) 1000))))
            (toggle-settings! [open?]
              (hide! "settings" (not open?))
              (.setAttribute (el "settings-toggle") "aria-expanded" (str open?)))
            (fetch! [seed draft]
              (js/clearTimeout @poll)
              (let [url (run-url base seed (assoc @state :draft draft))]
                (swap! state assoc :pending true :submitting (some? seed)
                       :prior-progress (.-textContent (el "progress")))
                (when (some? seed)
                  (text! "progress" "Waiting for the server to finish the round in progress, then starting…")
                  (sync-settings! el @state))
                (controls!)
                (-> (js/fetch url #js {:cache "no-store"})
                    (.then (fn [response]
                             (if (or (.-ok response) (= 400 (.-status response)))
                               (.json response)
                               (throw (js/Error. "Unable to fetch Alice’s rounds.")))))
                    (.then (fn [data]
                             (let [page (js->clj data :keywordize-keys true)]
                               (if (:error page) (refused! page) (receive! page (some? seed))))))
                    (.catch (fn [_]
                              (swap! state assoc :pending false :submitting false :playing false :status "stopped")
                              (sync-settings! el @state)
                              (text! "progress" "Could not read the live run. Try New run.")
                              (controls!))))))]
      (reset! plot-update (plots/mount! (el "over-time") world-at #(link! root %1 %2) manual! words))
      (.addEventListener (el "settings-toggle") "click" #(toggle-settings! (.-hidden (el "settings"))))
      (-> (js/fetch (str base "a1/settings") #js {:cache "no-store"})
          (.then #(.json %))
          (.then (fn [data]
                   (settings! root el state (js->clj data :keywordize-keys true))
                   (comparison!)))
          (.catch #(text! "setting-note" "Could not read the settings.")))
      (.addEventListener (el "seed-form") "submit"
        (fn [event]
          (.preventDefault event)
          (let [seed (.-valueAsNumber (el "seed"))]
            (when (and (not (:pending @state)) (playback/valid-seed? seed))
              (fetch! seed (:draft @state))))))
      (.addEventListener (el "previous-round") "click" #(manual! (dec (:round @state)) 0))
      (.addEventListener (el "next-round") "click" #(manual! (inc (:round @state)) 0))
      (.addEventListener (el "previous-step") "click" #(manual! (:round @state) (dec (:step @state))))
      (.addEventListener (el "next-step") "click" #(manual! (:round @state) (inc (:step @state))))
      (.addEventListener (el "play") "click" #(do (swap! state update :playing not) (schedule!)))
      (fetch! nil nil))))
