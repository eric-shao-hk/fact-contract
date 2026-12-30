(ns fact-contract.web
  "Minimal JDK HttpServer adapter for the fixture-backed demo.

  The handler is pure: it maps request path/method and the current data book to
  a response. Integrant starts and stops the actual server."
  (:require [cheshire.core :as json])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetSocketAddress)
   (java.nio.charset StandardCharsets)))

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

(defn make-handler
  "Return a pure request handler over a fixed data book map."
  [databook]
  (fn [^HttpExchange exchange]
    (try
      (let [method (.getRequestMethod exchange)
            path (.getPath (.getRequestURI exchange))]
        (cond
          (not= "GET" method)
          (send-json exchange 405 {:error "method not allowed"})

          (= "/" path)
          (send-response exchange 200 "text/html; charset=utf-8" index-html)

          (= "/api/databook" path)
          (send-json exchange 200 databook)

          :else
          (send-json exchange 404 {:error "not found"})))
      (catch Throwable t
        (send-json exchange 500 {:error (.getMessage t)}))
      (finally
        (.close exchange)))))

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
