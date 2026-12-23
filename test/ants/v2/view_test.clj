(ns ants.v2.view-test
  (:require [ants.v2.demo :as demo]
            [ants.v2.view :as view]
            [ants.v2.wire :as wire]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]])
  (:import [java.io StringReader StringWriter]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- with-run-file [f]
  (let [path (Files/createTempFile "ants-view-" ".edn" (make-array FileAttribute 0))]
    (try (f (str path)) (finally (Files/deleteIfExists path)))))

(defn- events [mode & args]
  (let [out (atom [])]
    (apply mode #(swap! out conj %) args)
    @out))

(defn- of-type [event xs] (filterv #(= event (:event %)) xs))

(deftest live-and-replay-agree
  (with-run-file
    (fn [path]
      (let [live (events view/live! 42 2 path)
            saved (edn/read-string (slurp path))
            replay (events view/replay! path)
            live-steps (of-type "step" live)
            replay-steps (of-type "step" replay)]
        (is (= ["start" "frame" "step" "frame" "step" "frame" "step" "end"]
               (mapv :event live) (mapv :event replay)))
        (is (= (of-type "frame" live) (of-type "frame" replay)))
        (is (= [:forage :return] (:actions saved)))
        (is (= [0 2 3] (:observations saved)))
        (is (= :ants.v2/run-v1 (:schema/id saved)))
        (is (= #{:schema/id :seed :horizon :actions :observations} (set (keys saved))))
        (is (= (mapv #(dissoc % :beta :posterior :elapsed_ms) live-steps)
               (mapv #(dissoc % :elapsed_ms) replay-steps)))
        (is (and (contains? (peek live-steps) :selected)
                 (nil? (:selected (peek live-steps)))
                 (not (contains? (peek live-steps) :effect))))
        (is (= "1/1" (:beta (first live-steps))))
        (is (every? #(not-any? (partial contains? %) [:beta :posterior]) replay-steps))
        (is (= {:run "valid" :QCountsValid "valid"} (:verdicts (peek live))))
        (is (= {} (:verdicts (peek replay))))
        (testing "A tampered cue stops replay before that action"
          (spit path (pr-str (assoc-in saved [:observations 1] 0)))
          (let [tampered (events view/replay! path)]
            (is (= ["start" "frame" "step" "frame" "error"] (mapv :event tampered)))
            (is (= {:event "error" :status "refused" :stage "replay"
                    :reason "observation-mismatch" :t 1} (peek tampered)))))
        (testing "Reject non-map EDN, extra forms and extra fields"
          (doseq [bad ["(1)" (str (pr-str saved) " {}") (pr-str (assoc saved :frames []))]]
            (spit path bad)
            (is (= [{:event "error" :status "refused" :stage "replay" :reason "invalid-run-file"}]
                   (events view/replay! path)))))))))

(deftest posterior-uses-only-certified-action-points-in-wire-order
  (let [p (fn [x] {:lo x :hi x})
        exact-masses [(p 3/4) (p 1/4)]
        state {:posterior-enclosure {:posterior (vec (repeat 16 (p 1/16)))}}
        verdict {:run :valid :counts {:QCountsValid :valid}}]
    (doseq [[masses expected] [[exact-masses ["3/4" "1/4"]]
                               [[{:lo 2/3 :hi 3/4} (p 1/4)] nil]
                               [[(p 1)] nil]
                               [nil nil]]]
      (with-redefs [demo/run-demo
                    (fn [_ _ {:keys [on-step]}]
                      (on-step {:t 0 :observation 0 :elapsed-ms 1
                                :state (assoc-in state [:action :masses] masses)})
                      {:status :ok :verdict verdict})]
        (let [stream (events view/live! 42 4 nil)
              step (first (of-type "step" stream))]
          (is (= ["forage" "return"] (:actions (first stream))))
          (if expected
            (is (= expected (:posterior step)))
            (is (not (contains? step :posterior)))))))))

(deftest indeterminate-is-not-a-success-or-saved-run
  (with-run-file
    (fn [path]
      (with-redefs [demo/run-demo (fn [_ _ _]
                                   {:status :indeterminate :stage :action :reason :action-masses-overlap})]
        (let [result (events view/live! 42 4 path)]
          (is (= ["start" "error"] (mapv :event result)))
          (is (= {:event "error" :status "indeterminate" :stage "action"
                  :reason "action-masses-overlap"} (peek result)))
          (is (= "" (slurp path))))))))

(defn- demo-wire-sha [h]
  (let [out (StringWriter.)]
    (wire/serve! (StringReader. (pr-str {:seed 42 :horizon h})) out)
    (.formatHex (HexFormat/of)
                (.digest (MessageDigest/getInstance "SHA-256")
                         (.getBytes (str out) StandardCharsets/UTF_8)))))

(deftest no-callback-demo-bytes-unchanged
  ;; Full stdout (trace, record and verdict), captured at 305ebc89a.
  (is (= "0c4f845e5c3c75e821bc2719025e16a48527c86a005362d691c8dfb7ac2a8b3c" (demo-wire-sha 2)))
  (is (= "1ccaeb97925d56b42483943a55fd5afd8d4dd704be57beacfd31dcd9d62ae51b" (demo-wire-sha 4))))
