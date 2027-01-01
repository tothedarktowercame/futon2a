(ns ants.worker.board-tutorial-test
  (:require [ants.worker.board-feed :as feed]
            [ants.worker.board-tutorial :as tutorial]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]))

(defn- policies [rows]
  (mapv (fn [[action f g risk ambiguity novelty qpi]]
          {"action" action "F" f "G" g "G.risk" risk "G.ambiguity" ambiguity
           "G.novelty" novelty "Q(π)" qpi})
        rows))

(defn- variables [u e beta rows]
  ;; The panel reads keywordized JSON; give constructed cases the same shape.
  (json/read-str (json/write-str
                  {"u" u "β" beta "E" (mapv (fn [[action value]] {"name" action "value" value}) e)
                   "policies" (policies rows)})
                 :key-fn keyword))

(deftest risk-decides-the-sentence
  ;; Same F, E, ambiguity, novelty; only risk separates the two policies.
  (let [sentence (tutorial/explain
                  (variables "follow" [["follow" 1] ["explore" 1]] 1
                             [["follow" 2.0 1.5 0.4 1.2 0.1 0.62]
                              ["explore" 2.0 1.81 0.71 1.2 0.1 0.21]])
                  6)]
    (is (= "Follow won (Q(π) 0.620000 vs explore 0.210000): its risk was 0.310000 lower; "
           (subs sentence 0 (count "Follow won (Q(π) 0.620000 vs explore 0.210000): its risk was 0.310000 lower; "))))
    (is (re-find #"ambiguity and novelty differ by less than 0\.02" sentence))))

(deftest novelty-decides-the-sentence
  (let [sentence (tutorial/explain
                  (variables "explore" [["explore" 1] ["exploit" 1]] 1
                             [["explore" 2.0 1.5 0.4 1.2 0.35 0.7]
                              ["exploit" 2.0 1.8 0.4 1.2 0.05 0.2]])
                  6)]
    (is (re-find #"its novelty was 0\.300000 higher" sentence))
    (is (re-find #"risk and ambiguity differ by less than 0\.02" sentence))))

(deftest habit-can-reverse-the-g-ordering
  ;; The winner's G is worse, but its habit is much stronger.
  (let [sentence (tutorial/explain
                  (variables "exploit" [["exploit" 8] ["explore" 1]] 1
                             [["exploit" 2.0 2.5 0.9 1.7 0.1 0.8]
                              ["explore" 2.0 1.4 0.4 1.1 0.1 0.15]])
                  6)]
    (is (re-find #"habit E was stronger \(8\.000000 vs 1\.000000\)" sentence))
    (is (re-find #"G alone favoured explore \(1\.400000 vs 2\.500000\); habit E \(8\.000000 vs 1\.000000\) outweighed it\."
                 sentence))))

(deftest a-tie-within-rounding-says-so
  (let [sentence (tutorial/explain
                  (variables "exploit" [["exploit" 1] ["explore" 1]] 1
                             [["exploit" 2.0 1.5 0.4 1.2 0.1 0.5000004]
                              ["explore" 2.0 1.6 0.5 1.2 0.1 0.4999996]])
                  6)]
    (is (= "Exploit and explore are tied within rounding (Q(π) 0.500000 each); their G differs by 0.100000."
           sentence))))

(deftest the-sentence-numbers-come-from-a-real-round
  ;; The numbers in the sentence equal differences computed from the feed row.
  (let [board (feed/create 1)]
    ((fn [] (feed/response board "from=1")
      (.join ^Thread (:producer @(:current board)) 30000)))
    (let [[status body] (feed/response board "from=1")
          _ (is (= 200 status))
          page (json/read-str body :key-fn keyword)
          rounded (:rounded page)
          workers (get-in page [:rounds 0 :workers])]
      (doseq [{:keys [variables] :as worker} workers]
        (when (= "ok" (:status worker))
          (let [{:keys [winner runner parts]} (tutorial/contributions variables)
                sentence (tutorial/explain variables rounded)
                number #(tutorial/fixed rounded %)
                qpi (keyword "Q(π)")]
            (is (string? sentence))
            (is (.contains ^String sentence (number (qpi winner))))
            (is (.contains ^String sentence (number (qpi runner))))
            (is (.contains ^String sentence (:action runner)))
            ;; The named term is the largest log-weight contribution from this row.
            (let [primary (key (first (sort-by (comp - val) parts)))
                  raw (double (case primary
                                :risk (- ((keyword "G.risk") runner) ((keyword "G.risk") winner))
                                :ambiguity (- ((keyword "G.ambiguity") runner) ((keyword "G.ambiguity") winner))
                                :novelty (- ((keyword "G.novelty") winner) ((keyword "G.novelty") runner))
                                :free-energy (- (:F runner) (:F winner))
                                :habit 0.0))]
              (when-not (= :habit primary)
                (is (.contains ^String sentence (number (Math/abs raw))))))))))))

(deftest every-panel-link-id-is-a-supplement-variable
  (let [ids (set (map #(get % "id")
                      (get (json/read-str (slurp (io/file "../futon2/holes/wm-aif-variables.json")))
                           "variables")))]
    (is (seq ids))
    (doseq [[label id] tutorial/variable-links]
      (is (contains? ids id) (str label " links to unknown supplement id " id)))))
