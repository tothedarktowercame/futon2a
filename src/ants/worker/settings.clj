(ns ants.worker.settings
  "Exact settings shared by ant models. A registry is an ordered vector of
  entries with a pure :apply function taking a configuration and a value."
  (:import [java.math BigInteger]))

(defn- fraction [value]
  (if (ratio? value) (str value) (str value "/1")))

(defn- parse-fraction [text]
  ;; Bound the entire field before constructing either integer.
  (when (and (string? text) (<= (count text) 64))
    (when-let [[_ n d] (re-matches #"([0-9]+)/([0-9]+)" text)]
      (let [denominator (BigInteger. d)]
        (when (pos? denominator)
          (/ (BigInteger. n) denominator))))))

(defn describe
  "Return JSON-ready entries in slider order, without the configuration functions."
  [registry]
  (mapv (fn [{:keys [default positions] :as entry}]
          (assoc (select-keys entry [:key :id :label :sentence])
                 :default (fraction default)
                 :positions (mapv fraction positions)))
        registry))

(defn- refuse [key reason]
  {:status :refused :error "invalid-setting" :key key :reason reason})

(defn effective
  "Apply at most one override. Use ordered [key text] pairs to retain duplicates.
  A map also works for callers that already have unique keys."
  [registry default-config fields]
  (let [entries (into {} (map (juxt :key identity) registry))
        defaults (update-vals entries #(fraction (:default %)))
        names (map first fields)
        occurrences (frequencies names)
        unknown (seq (remove #(contains? entries %) names))
        duplicate (some #(when (> (occurrences %) 1) %) names)
        [[key text] [second-key]] (seq fields)
        entry (get entries key)
        value (parse-fraction text)]
    (cond
      (empty? fields)
      {:status :ok :config default-config :settings defaults :changed []}

      unknown (refuse (first unknown) "unknown setting")
      duplicate (refuse duplicate "duplicate setting")
      (next fields) (refuse second-key "only one override is allowed")
      (nil? value)
      (refuse key "expected an unsigned n/d fraction with positive denominator (at most 64 characters)")

      (not (some #{value} (:positions entry))) (refuse key "value is outside the allowed positions")
      :else
      (let [actual (fraction value)
            default (get defaults key)
            changed (if (= actual default) [] [{:key key :default default :actual actual}])]
        {:status :ok :config ((:apply entry) default-config value)
         :settings (assoc defaults key actual) :changed changed}))))
