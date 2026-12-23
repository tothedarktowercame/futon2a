(ns build
  (:require [clojure.tools.build.api :as b]))

(defn uber [_]
  (let [class-dir "target/v2-classes"
        uber-file "target/ants-v2.jar"
        basis (b/create-basis {:project "deps.edn" :user nil :aliases [:v2]})]
    (b/delete {:path class-dir})
    (b/copy-dir {:src-dirs ["src/ants/v2" "resources/ants/v2"]
                 :target-dir (str class-dir "/ants/v2")})
    (b/compile-clj {:basis basis :src-dirs ["src"] :class-dir class-dir
                    :ns-compile '[ants.v2.main]})
    (b/uber {:class-dir class-dir :uber-file uber-file :basis basis :main 'ants.v2.main})
    {:uber-file uber-file}))
