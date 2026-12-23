(ns ants.v2.wire
  "Portable EDN boundary for the prepared counts-mode demo."
  (:require [ants.v2.demo :as demo]
            [clojure.edn :as edn]
            [clojure.walk :as walk]
            [futon2.aif.generic.shell.convert :as convert])
  (:import [java.io IOException PushbackReader Reader Writer]))

(def schema-id :ants.v2/a0-wire-v1)

(defn- refused [reason detail]
  (throw (ex-info "Refused v2 request" (assoc detail :wire/refusal reason))))

(defn- object-with-keys? [allowed value]
  (and (map? value) (every? allowed (keys value))))

(defn- label-vector? [xs]
  (and (vector? xs) (seq xs) (every? keyword? xs) (= (count xs) (count (distinct xs)))))

(def ^:private label-fields [:states :observations :actions :preference-extension])
(def ^:private model-fields
  ;; :delta-beta is an optional assertion, checked by demo/run-trial after decoding.
  (into #{:B :horizon :counts :rates :beta-prior :delta-beta
          :handed-D :novelty :record-options} label-fields))

(defn- exact-tree [path value receipts]
  (cond
    (integer? value) value
    (string? value)
    (let [result (convert/decimal-string->ratio value)]
      (when-not (= :ok (:status result))
        (refused (:reason result) {:path path}))
      (vswap! receipts assoc path (:receipt result))
      (:value result))
    (vector? value)
    (mapv (fn [i child] (exact-tree (conj path i) child receipts)) (range) value)
    (and (map? value) (every? keyword? (keys value)))
    (reduce-kv (fn [m k child] (assoc m k (exact-tree (conj path k) child receipts))) {} value)
    :else (refused :expected-integer-or-number-string {:path path})))

(defn- prepare-model [h model]
  (when-not (and (object-with-keys? model-fields model)
                 (every? #(label-vector? (get model %)) [:states :observations :actions])
                 (or (not (contains? model :preference-extension))
                     (= :repeat-last (:preference-extension model)))
                 (object-with-keys? #{:a :c :d :e} (:counts model))
                 (object-with-keys? #{:eta-a :eta-c :eta-e :omega-a :omega-c :omega-d :omega-e}
                                    (:rates model))
                 (or (not (contains? model :record-options))
                     (object-with-keys? #{:n :fuel} (:record-options model))))
    (refused :invalid-model-shape {}))
  (let [receipts (volatile! {})
        decoded (merge (select-keys model label-fields)
                       (exact-tree [] (apply dissoc model label-fields) receipts))]
    (when (and (contains? decoded :horizon) (not= h (:horizon decoded)))
      (refused :model-horizon-mismatch {:path [:horizon]}))
    ;; Engine options are finite JVM integer arguments, even when text such
    ;; as "64" was decoded by the shell to a Clojure BigInt.
    (let [options (reduce-kv
                   (fn [out k n]
                     (if (and (integer? n) (<= (if (= :n k) 1 0) n Long/MAX_VALUE))
                       (assoc out k (long n))
                       (refused :invalid-record-option {:path [:record-options k]})))
                   {} (:record-options decoded {}))]
      {:model (assoc decoded :horizon h :record-options options)
       :receipts @receipts})))

(defn handle-request [request]
  (try
    (when-not (and (object-with-keys? #{:seed :horizon :model} request)
                   (int? (:seed request)) (int? (:horizon request)))
      (refused :invalid-request {}))
    (let [{:keys [seed horizon]} request]
      (assoc (if (contains? request :model)
               (let [{:keys [model receipts]} (prepare-model horizon (:model request))]
                 (assoc (demo/run-trial seed model) :conversion-receipts receipts))
               (demo/run-demo seed horizon))
             :schema/id schema-id))
    (catch clojure.lang.ExceptionInfo ex
      (let [{:wire/keys [refusal] :as detail} (ex-data ex)]
        (if refusal
          (merge {:schema/id schema-id :status :refused :stage :request :reason refusal}
                 (dissoc detail :wire/refusal))
          (throw ex))))))

(defn- read-one [^Reader input]
  (let [reader (PushbackReader. input)
        eof (Object.)
        request (edn/read {:eof eof} reader)]
    (if (identical? eof (edn/read {:eof eof} reader)) request ::extra-form)))

(defn- read-request [input]
  (try
    (read-one input)
    (catch IOException _ ::invalid-edn)
    (catch RuntimeException _ ::invalid-edn)))

(defn- as-wire [result]
  (walk/postwalk (fn [x] (if (ratio? x) (str x) x)) result))

(defn emit! [^Writer output response]
  (let [encoded (as-wire response)]
    (binding [*out* output *print-length* nil *print-level* nil]
      (prn encoded)
      (flush))
    encoded))

(defn serve!
  "Read to EOF (exactly one EDN form), write one response, and return it as
  data. Typed refusals are ordinary responses; I/O writes can fail normally."
  [input output]
  (let [request (read-request input)
        result (case request
                 ::invalid-edn {:schema/id schema-id :status :refused :stage :request :reason :invalid-edn}
                 ::extra-form {:schema/id schema-id :status :refused :stage :request :reason :extra-form}
                 (handle-request request))]
    (emit! output result)))
