(ns ants.v2.main
  "Single EDN response on stdout. Positional arguments: optional seed and H."
  (:require [ants.v2.demo :as demo]))

(defn- cli-result [[seed horizon :as args]]
  (let [seed-value (if seed (parse-long seed) demo/default-seed)
        horizon-value (when horizon (parse-long horizon))]
    (if (or (> (count args) 2) (nil? seed-value) (and horizon (nil? horizon-value)))
      {:schema/id demo/schema-id :status :refused :stage :arguments :reason :usage
       :usage "clojure -M:v2 [seed [H]]"}
      (demo/run-demo seed-value horizon-value))))

(defn -main [& args]
  (let [result (cli-result args)]
    (when-not (= :ok (:status result))
      (binding [*out* *err*]
        (println "A0 demo:" (:status result) (:stage result) (:reason result))))
    (binding [*print-length* nil *print-level* nil]
      (prn result))))
