(ns ants.worker.server-test
  (:require [ants.v2.variables :as variables]
            [ants.v2.world :as world]
            [ants.worker.server :as server]
            [ants.worker.view :as view]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [futon2.aif.generic.trial :as trial]))

(defn- request [query]
  (let [[status body] (server/episode-response query)]
    [status (json/read-str body :key-fn keyword)]))

(def default-episode (delay (variables/episode)))

(deftest projection-matches-the-command-line-episode
  (let [{:keys [record trace worlds]} @default-episode
        verdict (trial/check-record record)
        [status response] (request nil)
        frames (view/steps response)]
    (is (= 200 status))
    (is (= "42" (:seed response)))
    (is (= {:run (name (:run verdict))
            :QCountsValid (name (get-in verdict [:counts :QCountsValid]))}
           (:verdict response)))
    (is (= 3 (count frames)))
    (is (= 17 (count view/ids)))
    (is (= (mapv (comp name world/observation-order :observation) trace)
           (mapv #(get-in % [:variables :o]) frames)))
    (is (= ["forage" "return" nil] (mapv #(get-in % [:variables :action]) frames)))
    (doseq [[frame step state] (map vector frames (:step record) worlds)]
      (let [v (:variables frame)]
        (is (= (name (:tile state)) (get-in v [:s :tile])))
        (is (= (mapv #(mapv str %) (:belief step)) (:belief v)))
        (is (= (str (:beta step)) (get-in v [:precision :beta])))
        (is (= (mapv str (get-in step [:precision :beta-bracket]))
               (get-in v [:precision :bracket])))
        (is (= (mapv str (:posterior step)) (:policy-posterior v)))
        (is (= (mapv (comp str :value) (:F step)) (:F v)))
        (is (= (mapv str (:G step)) (:G v)))))
    (is (= (mapv #(mapv str %) [(:eBefore record) (:eAfter record)])
           (get-in frames [2 :variables :learning-counts :E])))
    (is (nil? (get-in frames [1 :variables :learning-counts])))
    (is (= (:verdict response) (:verdict (view/snapshot response))))
    (is (= "Replay of a server-checked episode" (:mode (view/snapshot response))))
    (is (= [1 2 2] (mapv #(view/advance % frames) [0 1 2])))
    (is (nil? (view/steps (assoc-in response [:verdict :run] "invalid"))))
    (is (nil? (view/steps (update response :steps pop))))
    (is (nil? (view/steps (update-in response [:steps 1 :variables] dissoc :G.risk))))))

(deftest corrupted-record-is-never-released
  (let [bad (assoc-in @default-episode [:record :step 1 :action] 0)]
    ;; The original verdict is still valid. The service must check the record again.
    (is (= :valid (get-in bad [:verdict :run])))
    (with-redefs [variables/episode (constantly bad)]
      (let [[status response] (request "seed=42")]
        (is (= 422 status))
        (is (= #{:error} (set (keys response))))
        (is (nil? (view/steps response)))))))

(deftest seed-changes-the-observations
  (let [[status response] (request "seed=2")]
    (is (= 200 status))
    (is (= "2" (:seed response)))
    (is (= ["food-cue" "cargo-cue" "cargo-cue"]
           (mapv #(get-in % [:variables :o]) (view/steps response))))))

(deftest invalid-seed-is-rejected
  (doseq [query ["seed=" "seed=1.5" "seed=42&seed=2" "seed=9223372036854775808"]]
    (is (= 400 (first (request query))))))

(deftest a1-route-is-read-only
  (doseq [method ["POST" "PUT" "HEAD" "DELETE"]]
    (is (= 405 (first (server/route method "/a1/rounds" nil)))))
  (doseq [query ["seed=-1" "seed=10000" "seed=bad" "seed=24&seed=2" "from=-1" "from=1.5"]]
    (is (= [400 "text/plain"] (take 2 (server/route "GET" "/a1/rounds" query))))))

(deftest a1-settings-and-json-refusals
  (let [[status mime body] (server/route "GET" "/a1/settings" nil)
        entries (json/read-str body)]
    (is (= [200 "application/json"] [status mime]))
    (is (= 8 (count entries)))
    (is (= entries (json/read-str (json/write-str entries))))
    (is (= ["0/1" "1/16" "1/8" "3/16" "1/4"] (get-in entries [0 "positions"])))
    (is (= 405 (first (server/route "POST" "/a1/settings" nil)))))
  (let [[status mime body] (server/route "GET" "/a1/rounds" "seed=24&stop=3%2F32")]
    (is (= [400 "application/json"] [status mime]))
    (is (= {"error" "invalid-setting" "key" "stop" "reason" "value is outside the allowed positions"}
           (json/read-str body)))))
