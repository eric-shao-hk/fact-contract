(ns fact-contract.web
  "Minimal JDK HttpServer adapter for the fixture-backed demo.

  The handler is pure: it maps request path/method and the current data book to
  a response. Integrant starts and stops the actual server."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.demo.finding-review-store :as review-store])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetSocketAddress)
   (java.nio.charset StandardCharsets)
   (java.time Instant)
   (java.util UUID)))

(defn- send-response
  [^HttpExchange exchange status content-type body]
  (let [bytes (.getBytes (str body) StandardCharsets/UTF_8)]
    (.set (.getResponseHeaders exchange) "Content-Type" content-type)
    (.sendResponseHeaders exchange status (alength bytes))
    (with-open [out (.getResponseBody exchange)]
      (.write out bytes))))

(defn- send-json
  [exchange status data]
  (send-response exchange status
                 "application/json; charset=utf-8"
                 (json/generate-string data)))

(def ^:private index-html
  (slurp (io/resource "public/index.html")))

(defn- finding-by-id
  [databook finding-id]
  (first (filter #(= finding-id (:finding/id %))
                 (:databook/findings databook))))

(defn- conclusion-keyword
  [value]
  (cond
    (keyword? value) value
    (string? value) (keyword value)
    :else value))

(defn- review-entry
  [databook review]
  (let [finding (finding-by-id databook (:finding-review/finding-id review))
        status (if finding
                 (finding-review/review-status review finding)
                 :target-mismatch)]
    (cond-> {:finding-review review
             :finding-review/status status}
      finding (assoc :finding-review/finding-status
                     (finding-review/effective-status finding review)))))

(defn- all-review-entries
  [databook store]
  (mapv #(review-entry databook %) (review-store/all-reviews store)))

(defn- apply-finding-reviews
  [databook store]
  (let [reviews (review-store/review-map store)]
    (assoc databook
           :databook/findings
           (mapv (fn [finding]
                   (if-let [review (get reviews (:finding/id finding))]
                     (assoc finding :finding/status
                            (finding-review/effective-status finding review))
                     finding))
                 (:databook/findings databook)))))

(defn- read-json-body
  [^HttpExchange exchange]
  (let [body (slurp (.getRequestBody exchange))]
    (when-not (clojure.string/blank? body)
      (json/parse-string body true))))

(defn- normalize-response-evidence-refs
  [refs]
  (mapv (fn [ref]
          (-> ref
              (update :evidence/source keyword)
              (update :evidence/source-tier keyword)
              (update :evidence/record-type keyword)))
        (or refs [])))

(defn- create-finding-review!
  [databook store ^HttpExchange exchange]
  (try
    (let [body (or (read-json-body exchange) {})
          finding-id (:finding-id body)
          finding (finding-by-id databook finding-id)]
      (if-not finding
        (send-json exchange 404 {:error "finding not found"})
        (let [reviewed-at (or (:reviewed-at body) (str (Instant/now)))
              review (finding-review/finding-review
                      {:id (or (:review-id body)
                               (str "finding-review-" (UUID/randomUUID)))
                       :finding-id finding-id
                       :reviewer (:reviewer body)
                       :management-response (:management-response body)
                       :response-evidence-refs
                       (normalize-response-evidence-refs
                        (:response-evidence-refs body))
                       :conclusion (conclusion-keyword (:conclusion body))
                       :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
                       :reviewed-at reviewed-at})]
          (review-store/put-review! store review)
          (send-json exchange 201 (review-entry databook review)))))
    (catch Exception _
      (send-json exchange 400 {:error "invalid finding review"}))))

(defn make-handler
  "Return a request handler over a fixed data book map and finding-review store."
  ([databook]
   (make-handler databook (review-store/create-store)))
  ([databook store]
   (fn [^HttpExchange exchange]
     (try
       (let [method (.getRequestMethod exchange)
             path (.getPath (.getRequestURI exchange))]
         (cond
           (and (= "/api/finding-reviews" path)
                (= "POST" method))
           (create-finding-review! databook store exchange)

           (not= "GET" method)
           (send-json exchange 405 {:error "method not allowed"})

           (= "/" path)
           (send-response exchange 200 "text/html; charset=utf-8" index-html)

           (= "/api/databook" path)
           (send-json exchange 200
                      (assoc (apply-finding-reviews databook store)
                             :databook/finding-reviews
                             (all-review-entries databook store)))

           (= "/api/finding-reviews" path)
           (send-json exchange 200
                      {:finding-reviews (all-review-entries databook store)})

           :else
           (send-json exchange 404 {:error "not found"})))
       (catch Throwable t
         (send-json exchange 500 {:error (.getMessage t)}))
       (finally
         (.close exchange))))))

(defn start-server
  "Start a JDK HttpServer on port (0 selects an ephemeral port)."
  [handler port]
  (let [server (HttpServer/create (InetSocketAddress. port) 0)]
    (.createContext server "/" (reify HttpHandler
                                 (handle [_ exchange]
                                   (handler exchange))))
    (.start server)
    {:server server
     :port (.getPort (.getAddress server))}))

(defn stop-server
  [server-info]
  (when-let [^HttpServer server (:server server-info)]
    (.stop server 0))
  nil)
