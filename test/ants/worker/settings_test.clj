(ns ants.worker.settings-test
  (:require [ants.worker.settings :as settings]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]))

(def registry
  [{:key "choice" :id "c" :label "Preference" :sentence "The preference changes."
    :default 1/4 :positions [0 1/4 4]
    :apply #(assoc %1 :preference %2)}
   {:key "habit" :id "e" :label "Habit" :sentence "The habit changes."
    :default 1 :positions [1 2] :apply #(assoc %1 :habit %2)}])

(def config {:preference 1/4 :habit 1})

(deftest exact-fractions-are-canonical
  (doseq [text ["1/4" "2/8" "0001/0004" "100000000000000000000/400000000000000000000"]]
    (is (= (settings/effective registry config []) (settings/effective registry config [["choice" text]]))))
  (is (= {:status :ok :config {:preference 4 :habit 1}
          :settings {"choice" "4/1" "habit" "1/1"}
          :changed [{:key "choice" :default "1/4" :actual "4/1"}]}
         (settings/effective registry config {"choice" "8/2"})))
  (is (= "0/1" (get-in (settings/effective registry config [["choice" "0/99"]])
                       [:settings "choice"]))))

(deftest refusal-reasons-identify-the-field
  (doseq [[fields key reason]
          [[[["unknown" "1/4"]] "unknown" "unknown setting"]
           [[["choice" "1/4"] ["choice" "4/1"]] "choice" "duplicate setting"]
           [[["choice" "1/4"] ["habit" "1/1"] ["habit" "2/1"]] "habit" "duplicate setting"]
           [[["choice" "1/4"] ["unknown" "2/1"]] "unknown" "unknown setting"]
           [[["choice" "4/1"] ["habit" "2/1"]] "habit" "only one override is allowed"]
           [[["choice" "3/32"]] "choice" "value is outside the allowed positions"]]]
    (is (= {:status :refused :error "invalid-setting" :key key :reason reason}
           (settings/effective registry config fields))))
  (doseq [text [nil 1 1/4 0.25 "" "1" "/4" "1/" "1/0" "0/00" "1/2/3" "0.25" "1.0/4"
                "+1/4" "-1/4" "1/-4" "1/+4" " 1/4" "1 /4" "1/4 " "1/4\n" "1e0/4"
                "1/4e0" "１/４" (str (apply str (repeat 63 "0")) "1/4")]]
    (testing (pr-str text)
      (is (= {:status :refused :error "invalid-setting" :key "choice"
              :reason "expected an unsigned n/d fraction with positive denominator (at most 64 characters)"}
             (settings/effective registry config [["choice" text]]))))))

(deftest public-description-has-only-display-data
  (let [description (settings/describe registry)]
    (is (= description (json/read-str (json/write-str description) :key-fn keyword)))
    (is (= {:key "choice" :id "c" :label "Preference" :sentence "The preference changes."
            :default "1/4" :positions ["0/1" "1/4" "4/1"]}
           (first description)))))
