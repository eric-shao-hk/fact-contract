(ns fact-contract.web
  "Minimal JDK HttpServer adapter for the fixture-backed demo.

  The handler is pure: it maps request path/method and the current data book to
  a response. Integrant starts and stops the actual server."
  (:require
   [cheshire.core :as json]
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
  (str "<!doctype html>\n"
       "<html><head><meta charset=\"utf-8\">"
       "<title>Fact Contract Fixture Demo</title></head><body>\n"
       "<h1>Fact Contract Fixture Data Book</h1>\n"
       "<p>Synthetic fixture data. No QBO/Plaid login or network access.</p>\n"
       "<p>API: <a href=\"/api/databook\">/api/databook</a></p>\n"
       "<pre id=\"out\">Loading...</pre>\n"
       "<script>\n"
       "fetch('/api/databook').then(r => r.json()).then(d => {\n"
       "  document.getElementById('out').textContent = JSON.stringify(d, null, 2);\n"
       "});\n"
       "</script>\n"
       "</body></html>\n"))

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
