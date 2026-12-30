(ns fact-contract.web
  "Minimal JDK HttpServer adapter for the fixture-backed demo.

  The handler is pure: it maps request path/method and the current data book to
  a response. Integrant starts and stops the actual server."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [cognitect.transit :as transit]
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.databook-view :as view]
   [fact-contract.eql :as eql]
   [fact-contract.store.finding-review :as review-store])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.io ByteArrayInputStream ByteArrayOutputStream)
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

(def ^:private fulcro-html
  (slurp (io/resource "public/fulcro.html")))

(defn- conclusion-keyword
  [value]
  (cond
    (keyword? value) value
    (string? value) (keyword value)
    :else value))

(defn- send-ui-bundle
  [^HttpExchange exchange]
  (if-let [bundle (io/resource "public/js/fulcro/main.js")]
    (send-response exchange 200 "application/javascript; charset=utf-8"
                   (slurp bundle))
    (send-response exchange 404 "text/plain; charset=utf-8"
                   "Fulcro UI bundle is not built. Run: npm install && npm run build:ui")))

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

(defn- transit-read
  [body]
  (with-open [in (ByteArrayInputStream. (.getBytes body StandardCharsets/UTF_8))]
    (transit/read (transit/reader in :json))))

(defn- transit-write
  [data]
  (let [out (ByteArrayOutputStream.)]
    (transit/write (transit/writer out :json) data)
    (.toString out "UTF-8")))

(defn- send-transit
  [exchange status data]
  (send-response exchange status
                 "application/transit+json; charset=utf-8"
                 (transit-write data)))

(defn- handle-eql
  [databook store ^HttpExchange exchange]
  (try
    (let [query (transit-read (slurp (.getRequestBody exchange)))
          {:keys [status body]} (eql/execute {:databook databook
                                              :store store}
                                             query)]
      (send-transit exchange status body))
    (catch Throwable t
      (send-transit exchange 500 {:error (.getMessage t)}))))

(defn- create-finding-review!
  [databook store ^HttpExchange exchange]
  (try
    (let [body (or (read-json-body exchange) {})
          finding-id (:finding-id body)
          finding (view/finding-by-id databook finding-id)]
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
          (send-json exchange 201 (view/review-entry databook review)))))
    (catch Exception _
      (send-json exchange 400 {:error "invalid finding review"}))))

(defn make-handler
  "Return a request handler over a fixed data book map and finding-review store."
  ([databook]
   (make-handler databook (review-store/memory-store)))
  ([databook store]
   (fn [^HttpExchange exchange]
     (try
       (let [method (.getRequestMethod exchange)
             path (.getPath (.getRequestURI exchange))]
         (cond
           (and (= "/api/finding-reviews" path)
                (= "POST" method))
           (create-finding-review! databook store exchange)

           (and (= "/api/eql" path)
                (= "POST" method))
           (handle-eql databook store exchange)

           (not= "GET" method)
           (send-json exchange 405 {:error "method not allowed"})

           (= "/" path)
           (send-response exchange 200 "text/html; charset=utf-8" index-html)

           (or (= "/fulcro" path) (= "/fulcro/" path))
           (send-response exchange 200 "text/html; charset=utf-8" fulcro-html)

           (= "/js/fulcro/main.js" path)
           (send-ui-bundle exchange)

           (= "/api/databook" path)
           (send-json exchange 200
                      (assoc (view/apply-finding-reviews databook store)
                             :databook/finding-reviews
                             (view/all-review-entries databook store)))

           (= "/api/finding-reviews" path)
           (send-json exchange 200
                      {:finding-reviews
                       (view/all-review-entries databook store)})

           (= "/api/databook/history" path)
           (send-json exchange 200
                      (view/databook-history-response databook store))

           (= "/api/store/info" path)
           (send-json exchange 200
                      (view/store-info-response databook store))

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
