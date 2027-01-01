(ns ants.a1.compare
  "Keep one completed default and compare the rows already held by the page."
  (:require [ants.a1.plots :as plots]
            [clojure.string :as str]))

(defn remember [saved {:keys [seed engine active status rows]}]
  (cond
    (and (nil? active) (= status "complete") engine (seq rows))
    {:seed seed :engine engine :rows rows}

    (and (= seed (:seed saved)) (or (nil? engine) (= engine (:engine saved))))
    saved))

(defn- element! [parent tag class text]
  (let [el (.createElement js/document tag)]
    (when class (set! (.-className el) class))
    (when text (set! (.-textContent el) text))
    (.appendChild parent el)
    el))

(defn- summary! [cell row]
  (let [events (:events row)
        stops (keep #(when (get-in % [:variables :stop :stopped]) (:t %)) (:steps row))
        deliveries (count (filter :deposit events))]
    (element! cell "span" nil (str (get-in row [:after :store]) " stored · "
                                 deliveries (if (= 1 deliveries) " delivery" " deliveries")))
    (element! cell "span" nil (str (count events) " actions"))
    (element! cell "span" nil (str "Lower stops " (str/join ", " stops)))))

(defn- round-table! [parent baseline rows]
  (let [table (element! parent "table" "comparison-summary" nil)
        head (element! (element! table "thead" nil nil) "tr" nil nil)
        body (element! table "tbody" nil nil)
        index #(into {} (map (juxt :round identity) %))
        left (index baseline)
        right (index rows)]
    (doseq [label ["Round" "Default model" "Changed model"]]
      (set! (.-scope (element! head "th" nil label)) "col"))
    (doseq [round (sort (into (set (keys left)) (keys right)))]
      (let [line (element! body "tr" nil nil)]
        (set! (.-scope (element! line "th" nil (str round))) "row")
        (doseq [row [(left round) (right round)]]
          (let [cell (element! line "td" nil nil)]
            (when row (summary! cell row))))))))

(defn- signature [point]
  (when point
    (let [{:keys [u stop o]} (:variables point)]
      [u (:stopped stop) (:name o)])))

(defn- observation [point include-cue?]
  (if-not point
    "has no reading here"
    (let [{:keys [u stop o]} (:variables point)
          action (cond (:stopped stop) "stops"
                       u (str "chooses " u)
                       :else "takes no action")]
      (str (when (and include-cue? (:name o))
             (str "senses " (str/replace (:name o) "-" " ") " and "))
           action))))

(defn- divergence! [parent pairs baseline rows select!]
  (let [shared (into #{} (filter (set (map :round rows))) (map :round baseline))
        differs? (fn [[a b]] (and (contains? shared (:round (or a b)))
                                  (not= (signature a) (signature b))))
        [a b] (some #(when (differs? %) %) pairs)]
    (if-let [{:keys [round level run t]} (or a b)]
      (let [panel (element! parent "div" "comparison-divergence" nil)
            cue? (not= (get-in a [:variables :o :name]) (get-in b [:variables :o :name]))]
        (element! panel "h3" nil "First divergence")
        (element! panel "p" "divergence-text"
                  (str "Round " round ", " level (when (some? run) (str " run " run)) ", reading " t
                       ". The default " (observation a cue?) ". The changed model " (observation b cue?) "."))
        (when b
          (let [button (element! panel "button" "show-divergence" "Show this reading")]
            (set! (.-type button) "button")
            (.addEventListener button "click" #(select! (:round-index b) (:step-index b))))))
      (element! parent "p" "divergence-text"
                (if (seq shared) "The recorded actions, cues and stops agree so far."
                    "Waiting for a round in both runs.")))))

(defn render! [parent {:keys [baseline active engine rows pending]} label world-at link! select! default! words]
  (set! (.-textContent parent) "")
  (set! (.-hidden parent) (nil? active))
  (when active
    (cond
      (nil? baseline)
      (do (element! parent "p" nil "This page has no completed default run for this seed and engine.")
          (let [button (element! parent "button" "run-default" "Run the default first")]
            (set! (.-type button) "button")
            (set! (.-disabled button) (boolean pending))
            (.addEventListener button "click" default!)))

      (nil? engine)
      (element! parent "p" nil "Waiting for the engine revision before comparing with the saved default.")

      :else
      (let [saved (:rows baseline)
            pairs (plots/aligned saved rows world-at)]
        (element! parent "h2" nil "Compare with default")
        (element! parent "p" "comparison-label" label)
        (element! parent "p" "comparison-note"
                  "Once the runs part, they can consume the seeded cues at different readings, so a later difference may come from an earlier choice.")
        (divergence! parent pairs saved rows select!)
        (round-table! parent saved rows)
        (plots/comparison! parent pairs ["Default model" "Changed model"] link! words)))))
