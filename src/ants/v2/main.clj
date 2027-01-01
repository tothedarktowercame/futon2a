(ns ants.v2.main
  "UTF-8 EDN over stdin/stdout; no engine-owned entry point."
  (:gen-class)
  (:require [ants.v2.variables :as variables]
            [ants.v2.wire :as wire])
  (:import [java.io InputStreamReader OutputStreamWriter]
           [java.nio.charset StandardCharsets]))

(defn- serve [args]
  (let [output (OutputStreamWriter. System/out StandardCharsets/UTF_8)
        result (if (seq args)
                 (wire/emit! output {:schema/id wire/schema-id :status :refused
                                     :stage :request :reason :unexpected-arguments})
                 (wire/serve! (InputStreamReader. System/in StandardCharsets/UTF_8) output))]
    (when-not (= :ok (:status result))
      (binding [*out* *err*]
        (println "A0 demo:" (:status result) (:stage result) (:reason result))))))

(defn -main [& args]
  (if (= ["--variables"] (vec args))
    (variables/print-episode!)
    (serve args)))
