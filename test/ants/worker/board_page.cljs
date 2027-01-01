(ns ants.worker.board-page
  "Playback controls for the scripted drawing test only."
  (:require [ants.worker.board-ui :as board]
            [ants.worker.board-view :as view]))

(defn- element [id] (.getElementById js/document id))

(defn- play! [fixtures]
  (let [show! (board/mount! (element "board") (element "status"))
        index (atom 0)
        step! (fn [delta]
                (let [frames (get fixtures (keyword (.-value (element "fixture"))))
                      last-index (dec (count frames))
                      i (swap! index #(max 0 (min last-index (+ % delta))))
                      frame (get frames i)]
                  (show! frame)
                  (set! (.-textContent (element "round"))
                        (if (view/valid? frame) (str "Round " (:round frame)) "Refused"))
                  (set! (.-disabled (element "back")) (zero? i))
                  (set! (.-disabled (element "next")) (>= i last-index))))]
    (.addEventListener (element "fixture") "change" #(do (reset! index 0) (step! 0)))
    (.addEventListener (element "back") "click" #(step! -1))
    (.addEventListener (element "next") "click" #(step! 1))
    (.addEventListener js/document "keydown"
      (fn [event]
        (when-not (= "SELECT" (.. event -target -tagName))
          (case (.-key event)
            "ArrowRight" (step! 1)
            "ArrowLeft" (step! -1)
            nil))))
    (step! 0)))

(-> (js/fetch "frames.json")
    (.then #(.json %))
    (.then #(play! (js->clj % :keywordize-keys true)))
    (.catch #(set! (.-textContent (element "status")) "Board refused. Could not load the fixture.")))
