(ns ants.worker.ui
  (:require [ants.worker.view :as view]
            [clojure.string :as str]))

(defn- element [id] (.getElementById js/document id))
(defn- text! [id text] (set! (.-textContent (element id)) text))
(defn- disable! [id disabled] (set! (.-disabled (element id)) disabled))
(defn- append! [parent tag class text]
  (let [node (.createElement js/document tag)]
    (set! (.-className node) class)
    (set! (.-textContent node) text)
    (.appendChild parent node)))

(defn- decimal [q]
  (let [[n d] (str/split q #"/")]
    (if d
      (.toFixed (/ (js/Number n) (js/Number d)) 3)
      n)))

(defn- vector-label [xs]
  (str/join " · " (map decimal xs)))

(defn- state-label [{:keys [tile cargo? delivered?]}]
  (str tile " · " (cond delivered? "delivered" cargo? "carrying" :else "empty")))

(defn- summary [id values]
  (let [v (get values id)]
    (case id
      :o (str/replace v "-" " ")
      :s (state-label v)
      :action (or v "Trial finished")
      :belief (str "FR ≈ " (vector-label (second v)))
      :A (str "Home ≈ " (vector-label (first v)))
      :B (str "Home → cargo · " (str/join " / " (map #(get-in % [0 2]) v)))
      :precision (str "β ≈ " (decimal (:beta v)) " · γ ≈ " (decimal (:gamma v)))
      :learning-counts (if v
                         (str "FR habit · " (str/join " → " (map #(decimal (second %)) (:E v))))
                         "Pending finish")
      :E (vector-label v)
      (str "≈ " (vector-label v)))))

(defn- exact [v]
  (cond
    (nil? v) "No value at this step"
    (map? v) (str/join "\n" (for [[k x] v] (str (name k) "  " (exact x))))
    (vector? v) (if (vector? (first v))
                  (str/join "\n" (map exact v))
                  (str/join "   " v))
    :else (str v)))

(defn- link-to-variable! [link key]
  (set! (.-href link) (str view/supplement "#" key))
  (when-not (identical? js/window js/window.parent)
    (.addEventListener link "click"
      (fn [event]
        (when-not (or (.-ctrlKey event) (.-metaKey event) (.-shiftKey event) (.-altKey event))
          (.preventDefault event)
          (.postMessage js/window.parent #js {:type "ants:variable" :key key}
                        js/window.location.origin))))))

(defn- create-inspector! []
  (doseq [[group rows] view/groups]
    (append! (element "rows") "h3" "" group)
    (doseq [[id label meaning] rows]
      (let [key (name id)
            row (append! (element "rows") "details" (if (str/starts-with? key "G.") "sub" "") "")
            heading (append! row "summary" "" "")
            title (append! heading "span" "term" label)
            value (append! heading "span" "value" "")
            panel (append! row "div" "exact" "")
            full (append! panel "pre" "" "")
            link (append! panel "a" "" (str label " in the cheatsheet ↗"))]
        (append! title "span" "meaning" meaning)
        (set! (.-id value) (str "value-" key))
        (set! (.-id full) (str "exact-" key))
        (link-to-variable! link key)))))

(defn- inspect! [values]
  (doseq [id view/ids]
    (text! (str "value-" (name id)) (summary id values))
    (text! (str "exact-" (name id)) (exact (get values id)))))

(def effects
  {"picked-up" "Picked up food" "pickup-missed" "Missed the food"
   "delivered-food" "Delivered food" "returned-empty" "Returned empty"
   "kept-cargo" "Kept the food" "kept-delivery" "Delivery complete"
   "left-after-delivery" "Left home again"})

(defonce playback (atom {:index 0}))
(defonce timer (atom nil))

(defn- stop! []
  (js/clearTimeout @timer)
  (reset! timer nil))

(defn- render! []
  (let [{:keys [index frames mode seed]} @playback
        {:keys [variables]} (get frames index)
        {:keys [tile cargo? delivered?] :as state} (:s variables)
        effect (:effect (get frames (dec index)))
        board (element "board")
        finished? (= index (dec (count frames)))]
    (.setAttribute board "data-tile" tile)
    (.setAttribute board "data-carrying" (str cargo?))
    (.setAttribute board "data-delivered" (str delivered?))
    (.setAttribute board "aria-label" (str "Alice at " (state-label state)))
    (text! "position" (str "Alice at " tile))
    (text! "event" (str (get effects effect "Starting empty") " · "
                        (if-let [action (:action variables)]
                          (str "Next move: " action)
                          "Trial complete")))
    (doseq [i (range 3)]
      (let [node (aget (.-children (element "timeline")) i)]
        (if (= i index)
          (.setAttribute node "aria-current" "step")
          (.removeAttribute node "aria-current"))))
    (text! "heading" (str "Step " index " of 2"))
    (text! "status" (str mode " · Seed " seed " · Run and counts valid · "
                         (cond finished? "Finished" @timer "Playing" :else "Paused")))
    (disable! "step" finished?)
    (disable! "pause" finished?)
    (disable! "replay" false)
    (text! "pause" (if @timer "Pause" "Resume"))
    (inspect! variables)))

(defn- advance! []
  (swap! playback update :index view/advance (:frames @playback)))

(defn- play! []
  (stop!)
  (let [{:keys [frames index]} @playback]
    (when (< index (dec (count frames)))
      (reset! timer (js/setTimeout (fn [] (advance!) (play!)) 2400)))
    (render!)))

(defn- download! [episode]
  (let [link (element "download")
        blob (js/Blob. #js [(js/JSON.stringify (clj->js (view/snapshot episode)) nil 2)]
                       #js {:type "application/json"})]
    (when (.-href link) (js/URL.revokeObjectURL (.-href link)))
    (set! (.-href link) (js/URL.createObjectURL blob))
    (set! (.-hidden link) false)))

(defn- fetch-episode! [animate?]
  (stop!)
  (reset! playback {:index 0})
  (doseq [id ["run" "pause" "step" "replay"]] (disable! id true))
  (set! (.-hidden (element "download")) true)
  (set! (.-hidden (element "rows")) true)
  (set! (.-hidden (element "board")) true)
  (text! "position" "Checking the trial")
  (text! "event" "")
  (text! "heading" "Step inspector")
  (text! "status" "Computing a fresh episode…")
  (-> (js/fetch (str "episode?seed=" (js/encodeURIComponent (.-value (element "seed"))))
                #js {:cache "no-store"})
      (.then (fn [response] (.json response)))
      (.then (fn [body]
               (let [episode (js->clj body :keywordize-keys true)]
                 (if-let [frames (view/steps episode)]
                   (do
                     (reset! playback {:frames frames :index 0 :seed (:seed episode) :mode "Fresh run"})
                     (download! episode)
                     (set! (.-hidden (element "rows")) false)
                     (set! (.-hidden (element "board")) false)
                     (if animate? (play!) (render!)))
                   (throw (js/Error. (or (:error episode) "Incomplete or unchecked episode.")))))))
      (.catch (fn [error]
                (text! "position" "No episode")
                (text! "status" (str "Run failed. " (.-message error)))))
      (.finally #(disable! "run" false))))

(defn- listen! [id event handler]
  (.addEventListener (element id) event handler))

(create-inspector!)
(listen! "controls" "submit" (fn [event] (.preventDefault event) (fetch-episode! true)))
(listen! "pause" "click" #(if @timer (do (stop!) (render!)) (play!)))
(listen! "step" "click" #(do (stop!) (advance!) (render!)))
(listen! "replay" "click" #(do (swap! playback assoc :index 0 :mode "Replay") (play!)))
(fetch-episode! false)
