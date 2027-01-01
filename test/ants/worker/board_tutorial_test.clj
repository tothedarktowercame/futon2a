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
  (is (= (str "Follow won (Q(π) 0.620 vs explore 0.210). For it: risk 0.310 lower."
              " Net G 0.310 lower.")
         (tutorial/explain
          (variables "follow" [["follow" 1] ["explore" 1]] 1
                     [["follow" 2.0 1.5 0.4 1.2 0.1 0.62]
                      ["explore" 2.0 1.81 0.71 1.2 0.1 0.21]])
          6))))

(deftest novelty-decides-against-higher-risk
  ;; The winner's risk is higher, which counts against it; its novelty wins.
  (is (= (str "Explore won (Q(π) 0.700 vs exploit 0.200). For it: novelty 0.300 higher."
              " Against it: risk 0.100 higher. Net G 0.200 lower.")
         (tutorial/explain
          (variables "explore" [["explore" 1] ["exploit" 1]] 1
                     [["explore" 2.0 1.6 0.5 1.2 0.35 0.7]
                      ["exploit" 2.0 1.8 0.4 1.2 0.05 0.2]])
          6))))

(deftest beta-scales-the-g-terms
  (is (re-find #"Net G 0\.200 lower, which Q\(π\) divides by β 2\.000\."
               (tutorial/explain
                (variables "explore" [["explore" 1] ["exploit" 1]] 2
                           [["explore" 2.0 1.6 0.5 1.2 0.35 0.7]
                            ["exploit" 2.0 1.8 0.4 1.2 0.05 0.2]])
                6))))

(deftest habit-can-reverse-the-g-ordering
  ;; The winner's G is worse, but its habit is much stronger.
  (is (= (str "Exploit won (Q(π) 0.800 vs explore 0.150). For it: habit E 7.000 higher."
              " Against it: ambiguity 0.600 higher, risk 0.500 higher."
              " Net G 1.100 higher; G alone favoured explore.")
         (tutorial/explain
          (variables "exploit" [["exploit" 8] ["explore" 1]] 1
                     [["exploit" 2.0 2.5 0.9 1.7 0.1 0.8]
                      ["explore" 2.0 1.4 0.4 1.1 0.1 0.15]])
          6))))

(deftest a-tie-within-rounding-says-so
  (is (= "Exploit and explore are tied within rounding (Q(π) 0.500 each); their G differs by 0.100."
         (tutorial/explain
          (variables "exploit" [["exploit" 1] ["explore" 1]] 1
                     [["exploit" 2.0 1.5 0.4 1.2 0.1 0.5000004]
                      ["explore" 2.0 1.6 0.5 1.2 0.1 0.4999996]])
          6))))

(deftest the-sentence-numbers-come-from-a-real-round
  ;; The numbers in the sentence equal differences computed from the feed row,
  ;; and each term sits on the side its log-weight contribution says.
  (let [board (feed/create 1)]
    ((fn [] (feed/response board "from=1")
      (.join ^Thread (:producer @(:current board)) 30000)))
    (let [[status body] (feed/response board "from=1")
          _ (is (= 200 status))
          page (json/read-str body :key-fn keyword)
          workers (get-in page [:rounds 0 :workers])
          number #(tutorial/fixed 3 %)
          qpi (keyword "Q(π)")
          field {:risk (keyword "G.risk") :ambiguity (keyword "G.ambiguity")
                 :novelty (keyword "G.novelty") :free-energy :F}
          label {:risk "risk" :ambiguity "ambiguity" :novelty "novelty" :free-energy "F"}]
      (is (seq workers))
      (doseq [{:keys [variables] :as worker} workers]
        (when (= "ok" (:status worker))
          (let [{:keys [winner runner parts]} (tutorial/contributions variables)
                sentence (tutorial/explain variables (:rounded page))
                [for-part against-part] (let [i (.indexOf ^String sentence "Against it:")]
                                          (if (neg? i) [sentence ""]
                                              [(subs sentence 0 i) (subs sentence i)]))]
            (is (.contains ^String sentence (number (qpi winner))))
            (is (.contains ^String sentence (number (qpi runner))))
            (doseq [[part contribution] (dissoc parts :habit)
                    :when (> (Math/abs (double contribution)) 1e-6)]
              (let [d (- (double ((field part) winner)) (double ((field part) runner)))
                    phrase (str (label part) " " (number (Math/abs d)))]
                (is (.contains ^String (if (pos? contribution) for-part against-part) phrase)
                    (str phrase " on the wrong side of: " sentence))))))))))

(deftest every-panel-link-id-is-a-supplement-variable
  (let [ids (set (map #(get % "id")
                      (get (json/read-str (slurp (io/file "../futon2/holes/wm-aif-variables.json")))
                           "variables")))]
    (is (seq ids))
    (doseq [[label id] tutorial/variable-links]
      (is (contains? ids id) (str label " links to unknown supplement id " id)))))
