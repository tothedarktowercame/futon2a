(ns ants.a1.model-test
  (:require [ants.a1.model :as model]
            [ants.a1.world :as world]
            [ants.board.model :as board]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.generic.model :as generic]))

(def config (model/default-configuration))

(deftest only-the-default-builder-reads-the-resource
  (let [files (filter #(.isFile %) (file-seq (io/file "src/ants/a1")))
        readers (for [file files :when (re-find #"model\.edn" (slurp file))]
                  (.getName file))]
    (is (= ["model.clj"] readers))))

(defn- numbers [x]
  (filter number? (tree-seq coll? seq x)))

(deftest starting-counts-and-settings
  (doseq [[level d c] [[:upper [4 1 2 1] [1 5 3 8]]
                      [:lower [1 1 1 1] [1 6 6 2]]]]
    (testing (name level)
      (let [{:keys [counts rates carry beta-prior delta-beta] :as input} (model/input config level)]
        (is (= {:a [[8 1 1 1] [1 8 1 1] [1 1 8 1] [1 1 1 8]]
                :d d :c c :e [2 3 1 2]} counts))
        (is (every? pos? (numbers counts)))
        (is (= {:eta-a 1/4 :eta-c 1/16 :eta-e 1/4
                :omega-a 255/256 :omega-c 255/256 :omega-d 255/256 :omega-e 255/256}
               rates))
        (is (= 1 beta-prior))
        (is (= 1/4096 delta-beta))
        (is (= {:mode :rounded :grid-exponent 8} carry))
        (is (= 8 (get-in config [:common :carry :grid-exponent])))
        (is (= :fixed-reduction (:carry/b input)))
        (is (= :repeat-last (:preference-extension input))))))
  (is (= {:statistic :first-state-uncertainty :bound 1/8}
         (:stop-test (model/input config :lower))))
  (is (nil? (:stop-test (model/input config :upper)))))

(deftest engine-accepts-both-models
  (doseq [[level actions] [[:upper [:forage :tend]] [:lower [:inspect :work]]]]
    (testing (name level)
      (let [input (model/input config level)
            checked (generic/model-from-counts input)
            {:keys [A B C D E policy-order]} checked]
        (is (= :ok (:status checked)))
        (is (= world/observation-order (:states checked) (:observations checked)))
        (is (= actions (:actions checked)))
        (is (= 2 (:horizon checked)))
        (is (= [[0 0] [0 1] [1 0] [1 1]] policy-order (:policies E)))
        (is (= [2 3 1 2] (:weights E)))
        (is (= {:states 4 :observations 4 :actions 2 :policies 4} (:sizes checked)))
        (doseq [row (concat A (mapcat identity B) C [D])]
          (is (= 4 (count row)))
          (is (= 1 (reduce + row))))
        (is (every? #(or (integer? %) (ratio? %)) (numbers [input checked])))))))

(deftest the-lower-actions-predict-local-work
  (let [{:keys [B observations] :as input} (model/input config :lower)
        [inspect work] B]
    (is (= [:above-empty :above-carrying :below-empty :below-carrying] observations))
    (is (not-any? #(contains? input %) [:floor :upper-action :handed-D]))
    (is (= [[1 0 0 0] [0 1 0 0] [0 0 1 0] [0 0 0 1]] inspect))
    (is (= [1/4 3/4 0 0] (work 0)))
    (is (= [0 0 3/4 1/4] (work 3)))
    (is (= (inspect 1) (work 1)))
    (is (= (inspect 2) (work 2)))))

(deftest the-upper-actions-predict-a-floor-and-cargo
  (let [[forage tend] (:B (model/input config :upper))]
    (doseq [[i cargo] (map-indexed vector [[1/4 3/4] [0 1] [1 0] [3/4 1/4]])]
      (is (= (into cargo [0 0]) (forage i)))
      (is (= (into [0 0] cargo) (tend i))))))

(deftest novelty-is-rebuilt-from-current-counts
  (doseq [level [:upper :lower]]
    (let [fresh (model/input config level)
          counts (update-in (:counts fresh) [:a 0 1] inc)
          next-input (model/input config level counts)
          W (:novelty next-input)]
      (is (= (board/novelty-weights (:a (:counts fresh))) (:novelty fresh)))
      (is (= (board/novelty-weights (:a counts)) W))
      (is (= 5/24 (get-in W [1 0])))
      (is (= 3/176 (get-in W [1 1]))))))
