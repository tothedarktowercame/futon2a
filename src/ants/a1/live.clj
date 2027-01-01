(ns ants.a1.live
  "One watched run of Alice. Only the producer advances the feed."
  (:require [ants.a1.feed :as feed]
            [ants.a1.model :as model]
            [ants.a1.settings :as alice]
            [ants.worker.board-feed :as board]
            [ants.worker.board-playback :as playback]
            [ants.worker.settings :as registry]
            [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.net URLDecoder]
           [java.nio.charset StandardCharsets]
           [java.time Instant]
           [java.util UUID]))

(def settings {:seed 24 :limit 6}) ; provisional round limit

(defn create
  "Create an idle feed. The first valid read starts the producer."
  ([] (create (:limit settings)))
  ([limit]
   {:pre [(pos-int? limit)]}
   {:limit limit :current (atom nil) :producer (atom nil)}))

(defn description []
  (json/write-str (registry/describe alice/registry)))

(defn- decode [text]
  (try (URLDecoder/decode text StandardCharsets/UTF_8)
       (catch IllegalArgumentException _ nil)))

(defn- field [part]
  (let [[k v] (str/split part #"=" 2)]
    [(or (decode k) k) (some-> v decode)]))

(defn- unsigned [text]
  (when (and text (re-matches #"[0-9]+" text))
    (parse-long text)))

(defn- parse-query [query]
  (let [pairs (mapv field (when query (str/split query #"&" -1)))
        {controls true overrides false} (group-by #(contains? #{"seed" "from" "run"} (first %)) pairs)
        fields (into {} controls)
        seed (unsigned (get fields "seed"))
        from (unsigned (get fields "from" "0"))
        run-id (get fields "run")]
    (cond
      (or (not= (count controls) (count fields))
          (not (nat-int? from))
          (and (contains? fields "run") (str/blank? run-id))
          (and (contains? fields "seed") (not (playback/valid-seed? seed))))
      nil

      (and (seq overrides) (nil? seed))
      {:status :refused :error "invalid-setting" :key (ffirst overrides)
       :reason "a setting requires a seed"}

      :else
      (let [effective (when seed (alice/effective (model/default-configuration) overrides))]
        (if (= :refused (:status effective))
          effective
          {:seed seed :from from :run-id run-id :effective effective})))))

(defn- new-run [seed {:keys [config settings changed]}]
  {:run (str (UUID/randomUUID)) :seed seed :started-at (str (Instant/now))
   :settings settings :changed changed
   :state "running" :rounds [] :feed (feed/start config seed)})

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
      :else (assoc updated :feed advanced))))

(defn- produce! [{:keys [current limit] :as live}]
  (loop []
    (when-let [{:keys [run feed]} (next-work live)]
      (let [advanced (try (feed/advance feed) (catch Exception e e))]
        (locking current
          ;; A replacement can arrive during an expensive trial. Discard its
          ;; result and switch runs at the boundary, with no overlapping work.
          (when (= run (:run @current))
            (if (instance? Exception advanced)
              (swap! current assoc :state "stopped" :reason
                     (or (ex-message advanced) "round-computation-failed"))
              (swap! current publish advanced limit))))
        (recur)))))

(defn- read-run! [{:keys [current producer limit] :as live} {:keys [seed from run-id effective]}]
  (locking current
    (let [snapshot @current
          run (cond
                (and (nil? snapshot) (nil? seed))
                (new-run (:seed settings) (alice/effective (model/default-configuration) []))
                (nil? seed) snapshot
                (= [seed (:settings effective)] [(:seed snapshot) (:settings snapshot)]) snapshot
                :else (new-run seed effective))
          from (if (and run-id (not= run-id (:run run))) 0 from)
          rows (:rounds run)
          updated (assoc run :last-read (System/nanoTime)
                         :highest (max (count rows) (or (:highest run) 0) from))]
      (reset! current updated)
      (when (and (= "running" (:state run)) (nil? @producer))
        (let [thread (doto (Thread. #(produce! live) "ants-a1-rounds") (.setDaemon true))]
          (reset! producer thread)
          (.start thread)))
      (.notifyAll current)
      (assoc (select-keys run [:seed :run :started-at :state :reason :engine :settings :changed])
             :limit limit :rounds (subvec rows (min from (count rows)))))))

(defn http-response [live query]
  (let [request (parse-query query)]
    (cond
      (nil? request)
      [400 "text/plain" (str "Use seed= followed by a whole number from 0 to " playback/max-seed
                             " and from= followed by a nonnegative whole round number.")]
      (= :refused (:status request))
      [400 "application/json" (json/write-str (select-keys request [:error :key :reason]))]
      :else [200 "application/json" (json/write-str (read-run! live request))])))

(defn response [live query]
  (let [[status _ body] (http-response live query)]
    [status body]))
