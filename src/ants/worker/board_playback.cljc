(ns ants.worker.board-playback
  "Check the display contract and append only complete, consecutive pages."
  (:require [ants.worker.board-view :as view]
            [clojure.string :as str]))

(def max-seed 9999)

(defn valid-seed? [seed]
  (and (nat-int? seed) (<= seed max-seed)))

(defn- instant?* [value]
  (and (string? value) (re-matches #"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d+)?Z" value)))

(defn busy-message [{:keys [seed started-at retry-after-s]}]
  (when (and (valid-seed? seed) (instant?* started-at) (pos-int? retry-after-s))
    (str "Seed " seed " is being watched. Try again in " retry-after-s
         (if (= 1 retry-after-s) " second" " seconds") " if no one reads it again.")))

(defn cue-text [cue]
  (str (get ["Home" "Open ground" "Food" "Trail"] (mod cue 4))
       (if (< cue 4) " · Empty" " · Carrying food")))

(defn round-state [{:keys [done computed]} revision playing]
  (if (and playing (not done) (= revision computed))
    (str "live: waiting for round " (inc revision))
    "stored round from this run"))

(defn trial-count [workers]
  (let [checked (count (filter #(= "ok" (:status %)) workers))]
    (if (= checked (count workers) 6)
      "six checked trials"
      (str checked " of " (count workers) " trials checked"))))

(defn- scores? [policies]
  (and (vector? policies)
       (= ["exploit" "explore" "follow" "return"] (mapv :action policies))
       (every? (fn [{:keys [G posterior]}]
                 (and (number? G) (number? posterior) (<= 0 posterior 1)))
               policies)))

(defn- worker? [ant {:keys [name cue cue-changed status reason action policies policy-source checks ms]}]
  (and (= name (:name ant)) (= action (:action ant))
       (or (nil? ms) (nat-int? ms))
       (integer? cue) (<= 0 cue 7) (boolean? cue-changed)
       (map? checks)
       (every? #(contains? checks %) [:record :counts :completion :seam])
       (if (= "ok" status)
         (and (= "record" policy-source) (scores? policies)
              (some #(= action (:action %)) policies)
              (= "valid" (:record checks) (:counts checks))
              (= "ok" (:completion checks)) (or (nil? (:seam checks)) (= "ok" (:seam checks))))
         (and (string? status) (not (str/blank? status))
              (string? reason) (not (str/blank? reason)) (nil? action)
              (case policy-source
                nil (nil? policies)
                "enclosure-midpoints" (scores? policies)
                "record" (scores? policies)
                false)))))

(defn- valid-round? [revision roster size {:keys [frame workers computed-at compute-ms] :as row}]
  (and (= revision (:revision row) (:round frame))
       (instant?* computed-at)
       (nat-int? compute-ms)
       (view/valid? frame) (= size [(:width frame) (:height frame)])
       (vector? workers) (= roster (mapv :name workers) (mapv :name (:ants frame)))
       (every? true? (map worker? (:ants frame) workers))))

(defn accept
  "Return the extended snapshot or nil. Never append part of a bad page."
  [previous {:keys [rounds computed cap done rounded roster size] :as page}]
  (let [received (count (:rounds previous))
        end (+ received (count rounds))]
    (when (and (valid-seed? (:seed page)) (instant?* (:started-at page))
               (vector? rounds) (nat-int? computed) (pos-int? cap)
               (<= end computed cap) (<= (get previous :computed 0) computed)
               (boolean? done) (nat-int? rounded) (vector? roster) (seq roster)
               (or (nil? (:stop-reason page)) (string? (:stop-reason page)))
               (or (seq rounds) (= received computed))
               (or (empty? previous)
                   (= (select-keys previous [:seed :size :roster :rounded :cap :engine])
                      (select-keys page [:seed :size :roster :rounded :cap :engine])))
               (or (nil? (:started-at previous)) (= (:started-at previous) (:started-at page)))
               (every? true? (map-indexed #(valid-round? (+ received 1 %1) roster size %2) rounds)))
      (assoc page :rounds (into (vec (:rounds previous)) rounds)))))

(defn finished? [{:keys [done rounds computed]}]
  (and done (= (count rounds) computed)))
