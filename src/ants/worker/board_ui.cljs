(ns ants.worker.board-ui
  (:require [ants.worker.board-view :as view]))

(defn- append! [parent tag class]
  (let [node (.createElement js/document tag)]
    (set! (.-className node) class)
    (.appendChild parent node)))

(defn- position! [node x y]
  (set! (.. node -style -left) (str x "px"))
  (set! (.. node -style -top) (str y "px")))

(defn- angle [[dx dy]]
  (str (js/Math.atan2 dy dx) "rad"))

(defn- rotate! [node direction]
  (set! (.. node -style -transform) (str "rotate(" (angle direction) ")")))

(defn- site! [grid center cell {:keys [home stock arrow strength]}]
  (let [site (append! grid "div" "site")
        [x y] (center cell)]
    (position! site x y)
    (when home
      (.setAttribute (append! site "span" "nest") "aria-label" "Nest"))
    (when (some? stock)
      (let [food (append! site "span" "food")]
        (set! (.-textContent food) stock)
        (.setAttribute food "aria-label" (str "Food: " stock))))
    (when arrow
      (let [mark (append! site "span" "mark")]
        (set! (.-textContent mark) "→")
        (rotate! mark arrow)
        (set! (.. mark -style -opacity) strength)
        (.setAttribute mark "aria-label" (str "Return mark " (* strength 100) "%"))))
    (let [w (.-offsetWidth site) h (.-offsetHeight site)]
      [(- x (/ w 2)) (- y (/ h 2)) w h])))

(defn- sites [{:keys [home food marks]}]
  (reduce (fn [m {:keys [cell] :as row}] (update m cell merge row))
          {home {:home true}} (concat food marks)))

(defn- worker! [board name select!]
  (let [line (append! board "span" "leader")
        dot (append! board "span" "dot")
        button (append! board "button" "worker")
        insect (append! button "span" "insect")]
    (append! insect "i" "legs")
    (append! insect "i" "crumb")
    (set! (.-textContent (append! button "span" "name")) name)
    (.addEventListener button "click" #(select! name))
    {:button button :insect insect :dot dot :line line}))

(defn- place! [{:keys [button insect dot line]} {:keys [heading cargo cell name action]}
               [cx cy] [x y w h] selected]
  (let [dx (- (+ x (/ w 2)) cx) dy (- (+ y (/ h 2)) cy)]
    (position! dot cx cy)
    (position! line cx cy)
    (set! (.. line -style -width) (str (js/Math.hypot dx dy) "px"))
    (rotate! line [dx dy])
    (position! button x y)
    (rotate! insect heading)
    (.setAttribute button "aria-pressed" (str (= selected name)))
    (.setAttribute button "data-cargo" (str cargo))
    (.setAttribute button "aria-label"
                   (str name " at " (first cell) ", " (second cell)
                        (when cargo ", carrying food") (when action (str ", " action))))))

(defn- layout! [board grid {:keys [width height ants] :as frame} workers selected]
  (let [w (.-clientWidth board)
        size (/ w width)
        h (* size height)
        center (fn [[x y]] [(* size (+ x 0.5)) (* size (+ y 0.5))])]
    (.replaceChildren grid)
    (set! (.. grid -style -height) (str h "px"))
    (set! (.. grid -style -backgroundSize) (str size "px " size "px"))
    (let [landmarks (mapv (fn [[cell data]] (site! grid center cell data)) (sites frame))
          anchors (mapv (fn [{:keys [cell]}]
                          (let [[x y] (center cell)] [(- x 4) (- y 4) 8 8])) ants)
          boxes (reduce (fn [occupied {:keys [name cell] :as ant}]
                          (let [{:keys [button] :as worker} (workers name)
                                point (center cell)
                                box (view/label-box [w h] point
                                                    [(.-offsetWidth button) (.-offsetHeight button)]
                                                    occupied)]
                            (place! worker ant point box selected)
                            (conj occupied box)))
                        (into landmarks anchors) ants)]
      (set! (.. board -style -height)
            (str (reduce max h (map (fn [[_ y _ bh]] (+ y bh)) boxes)) "px")))))

(defn mount!
  "Return a function that accepts one projection at a time. Selection stays
  on the board element and is also sent as a board-select event."
  [board status]
  (let [state (atom {})
        select! (fn [name]
                  (swap! state assoc :selected name)
                  (.setAttribute board "data-selected" name)
                  (let [{:keys [frame workers]} @state
                        {:keys [cell cargo action]} (first (filter #(= name (:name %)) (:ants frame)))]
                    (doseq [[id {:keys [button]}] workers]
                      (.setAttribute button "aria-pressed" (str (= name id))))
                    (set! (.-textContent status)
                          (str name " · " (first cell) ", " (second cell)
                               (if cargo " · Carrying food" " · Empty")
                               (when action (str " · " action))))
                    (.dispatchEvent board (js/CustomEvent. "board-select"
                                             #js {:detail #js {:name name :round (:round frame)}}))))
        redraw! (fn []
                  (let [{:keys [grid frame workers selected]} @state]
                    (when frame (layout! board grid frame workers selected))))]
    (.addEventListener js/window "resize" redraw!)
    (fn [frame]
      (if-not (view/valid? frame)
        (do (.replaceChildren board)
            (.removeAttribute board "data-selected")
            (set! (.-hidden board) true)
            (reset! state {})
            (set! (.-textContent status) "Board refused. Invalid frame or position."))
        (let [names (mapv :name (:ants frame))
              same? (and (:frame @state) (= names (mapv :name (get-in @state [:frame :ants]))))
              selected (view/focal-name frame (:selected @state))]
          (set! (.-hidden board) false)
          (when-not same?
            (.replaceChildren board)
            (reset! state {:grid (append! board "div" "grid")
                           :workers (into {} (map (fn [name] [name (worker! board name select!)]) names))}))
          (swap! state assoc :frame frame :selected selected)
          (redraw!)
          (if selected
            (select! selected)
            (do (.removeAttribute board "data-selected")
                (set! (.-textContent status) "No ants on this board."))))))))
