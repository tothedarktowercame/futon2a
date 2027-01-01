(ns ants.a1.live
  "One watched run of Alice. Only the producer advances the feed."
  (:require [ants.a1.feed :as feed]
            [ants.worker.board-feed :as board]
            [ants.worker.board-playback :as playback]
            [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.time Instant]))

(def settings {:seed 24 :limit 6}) ; provisional round limit

(defn create
  "Create an idle feed. The first valid read starts the producer."
  ([] (create (:limit settings)))
  ([limit]
   {:pre [(pos-int? limit)]}
   {:limit limit :current (atom nil) :producer (atom nil)}))

(defn- parse-query [query]
  (let [parts (if (nil? query) [] (str/split query #"&" -1))
        fields (into {} (keep #(some-> (re-matches #"(seed|from)=([0-9]+)" %) (subvec 1))) parts)
        seed (some-> (get fields "seed") parse-long)
        from (parse-long (get fields "from" "0"))]
    (when (and (= (count fields) (count parts)) from
               (or (not (contains? fields "seed")) (playback/valid-seed? seed)))
      {:seed seed :from from})))

(defn- new-run [seed]
  {:token (Object.) :seed seed :started-at (str (Instant/now))
   :state "running" :rounds [] :run (feed/start seed)})

(defn- next-work [{:keys [current producer]}]
  (locking current
    (loop []
      (let [{:keys [state rounds highest last-read] :as snapshot} @current]
        (cond
          (not= "running" state) (reset! producer nil)
          (and (< (count rounds) (+' highest (:ahead board/settings)))
               (< (- (System/nanoTime) last-read) (* 1000000000 (:idle-seconds board/settings))))
          snapshot
          :else (do (.wait current) (recur)))))))

(defn- publish [snapshot advanced limit]
  (let [row (:row advanced)
        rows (conj (:rounds snapshot) row)
        updated (cond-> (assoc snapshot :rounds rows)
                  (get row "engine") (assoc :engine (get row "engine")))]
    (cond
      (not= "ok" (get row "status"))
      (assoc updated :state "stopped" :reason (or (get row "reason") (get row "status")))
      (= limit (count rows)) (assoc updated :state "complete")
      :else (assoc updated :run advanced))))

(defn- produce! [{:keys [current limit] :as live}]
  (loop []
    (when-let [{:keys [token run]} (next-work live)]
      (let [advanced (try (feed/advance run) (catch Exception e e))]
        (locking current
          ;; A replacement can arrive during an expensive trial. Discard its
          ;; result and switch seeds at the boundary, with no overlapping work.
          (when (identical? token (:token @current))
            (if (instance? Exception advanced)
              (swap! current assoc :state "stopped" :reason
                     (or (ex-message advanced) "round-computation-failed"))
              (swap! current publish advanced limit))))
        (recur)))))

(defn- read-run! [{:keys [current producer limit] :as live} {:keys [seed from]}]
  (locking current
    (let [snapshot @current
          seed (or seed (:seed snapshot) (:seed settings))
          run (if (= seed (:seed snapshot)) snapshot (new-run seed))
          rows (:rounds run)
          updated (assoc run :last-read (System/nanoTime)
                         :highest (max (count rows) (or (:highest run) 0) from))]
      (reset! current updated)
      (when (and (= "running" (:state run)) (nil? @producer))
        (let [thread (doto (Thread. #(produce! live) "ants-a1-rounds") (.setDaemon true))]
          (reset! producer thread)
          (.start thread)))
      (.notifyAll current)
      (assoc (select-keys run [:seed :started-at :state :reason :engine])
             :limit limit :rounds (subvec rows (min from (count rows)))))))

(defn response [live query]
  (if-let [request (parse-query query)]
    [200 (json/write-str (read-run! live request))]
    [400 (str "Use seed= followed by a whole number from 0 to " playback/max-seed
              " and from= followed by a nonnegative whole round number.")]))
