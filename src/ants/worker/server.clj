(ns ants.worker.server
  "Local, single-request viewer for the checked counted A0 episode."
  (:require [ants.a1.live :as live]
            [ants.v2.demo :as demo]
            [ants.v2.variables :as variables]
            [ants.v2.world :as world]
            [ants.worker.board-feed :as feed]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.walk :as walk]
            [futon2.aif.generic.trial :as trial])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]))

(def port 8186)
(defonce ^:private board (feed/create))
(defonce ^:private alice (live/create))

(defn- counts [record]
  (let [whole (:wholeCounts record)]
    {:A [(:aBefore whole) (:aAfter whole)]
     :C [(:cBefore whole) (:cAfter whole)]
     :D [(:dBefore record) (:dAfter record)]
     :E [(:eBefore record) (:eAfter record)]}))

(defn- frame [record step state trace]
  (let [t (:step step)
        beta (:beta step)
        action (:action step)]
    {:t t
     :effect (:effect trace)
     :variables
     {:o (world/observation-order (:obs step))
      :s (select-keys state [:tile :cargo? :delivered?])
      :belief (:belief step)
      :A (:A step)
      :B (:B step)
      :C (get (:C step) t)
      :D (:D step)
      :E (mapv :value (:E step))
      :F (mapv :value (:F step))
      :G (:G step)
      :G.risk (mapv :value (:risk step))
      :G.ambiguity (mapv :value (:ambiguity step))
      :G.novelty (mapv :value (:novelty step))
      :policy-posterior (:posterior step)
      :action (when (some? action) (world/action-order action))
      :precision {:beta beta :gamma (/ 1 beta)
                  :bracket (get-in step [:precision :beta-bracket])}
      :learning-counts (when (= t (:stop record)) (counts record))}}))

(defn- project [{:keys [record seed worlds trace]} verdict]
  ;; Keep exact numbers as text, including integers too large for JSON numbers.
  (let [steps (mapv (fn [step state row]
                      (update (frame record step state row) :variables
                              #(walk/postwalk (fn [v] (if (number? v) (str v) v)) %)))
                    (:step record) worlds trace)]
    {:seed (str seed)
     :verdict {:run (:run verdict) :QCountsValid (get-in verdict [:counts :QCountsValid])}
     :steps steps}))

(defn- checked-episode [seed]
  (let [{:keys [record trace worlds horizon] :as episode} (variables/episode seed)
        verdict (trial/check-record record)
        checked (demo/check-completion horizon {:record record :verdict verdict} trace)]
    (when (and (= :ok (:status checked)) (= (count worlds) (count trace)))
      (project episode verdict))))

(defn- parse-seed [query]
  (if (nil? query)
    demo/default-seed
    (when-let [[_ seed] (re-matches #"seed=(-?[0-9]{1,19})" query)]
      (parse-long seed))))

(defn episode-response [query]
  (if-let [seed (parse-seed query)]
    (try
      (if-let [episode (checked-episode seed)]
        [200 (json/write-str episode)]
        [422 (json/write-str {:error "Record check failed. No episode was released."})])
      (catch clojure.lang.ExceptionInfo _
        [422 (json/write-str {:error "The engine refused this episode."})]))
    [400 (json/write-str {:error "Enter a whole number in the signed 64-bit range."})]))

(def ^:private assets
  {"/" ["text/html" (io/resource "ants/worker/index.html")]
   "/worker.css" ["text/css" (io/resource "ants/worker/worker.css")]
   "/worker.js" ["text/javascript" (io/file "target/worker/worker.js")]
   "/board" ["text/html" (io/resource "ants/worker/board.html")]
   "/board.css" ["text/css" (io/resource "ants/board-view/board.css")]
   "/board.js" ["text/javascript" (io/file "target/worker/board.js")]
   "/a1" ["text/html" (io/resource "ants/a1/a1.html")]
   "/a1.css" ["text/css" (io/resource "ants/a1/a1.css")]
   "/a1.js" ["text/javascript" (io/file "target/worker/a1.js")]})

(defn route [method path query]
  (cond
    (not= "GET" method) [405 "text/plain" "GET only"]
    (= path "/board/rounds")
    (let [[status body] (feed/response board query)]
      [status (if (= status 400) "text/plain" "application/json") body])
    (= path "/a1/rounds")
    (let [[status body] (live/response alice query)]
      [status (if (= status 400) "text/plain" "application/json") body])
    (= path "/episode")
    (let [[status body] (episode-response query)]
      [status "application/json" body])
    (contains? assets path)
    (let [[mime source] (assets path)]
      [200 mime (slurp source :encoding "UTF-8")])
    :else [404 "text/plain" "Page not found"]))

(defn- serve! [^HttpExchange exchange]
  (with-open [exchange exchange]
    (let [uri (.getRequestURI exchange)
          [status mime body] (try
                               (route (.getRequestMethod exchange) (.getPath uri) (.getRawQuery uri))
                               (catch Exception _
                                 [500 "text/plain" "Unable to complete this request."]))
          bytes (.getBytes ^String body StandardCharsets/UTF_8)
          headers (.getResponseHeaders exchange)]
      (.set headers "Content-Type" (str mime "; charset=utf-8"))
      (.set headers "Cache-Control" "no-store")
      (.sendResponseHeaders exchange status (alength bytes))
      (with-open [output (.getResponseBody exchange)]
        (.write output bytes)))))

(defn -main [& _]
  (when-not (.isFile (io/file "target/worker/worker.js"))
    (throw (ex-info "Build the viewer first with -M:worker-build" {})))
  ;; The default HttpServer executor handles requests on its single dispatch thread.
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" port) 0)]
    (.createContext server "/" (reify HttpHandler (handle [_ request] (serve! request))))
    (.start server)
    (println (str "Alice is at http://127.0.0.1:" port "/"))))
