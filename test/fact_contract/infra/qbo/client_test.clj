(ns fact-contract.infra.qbo.client-test
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.infra.qbo.client :as client]
   [fact-contract.infra.qbo.token-store :as token-store])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetSocketAddress)
   (java.nio.charset StandardCharsets)
   (java.nio.file Files)
   (java.nio.file.attribute FileAttribute)
   (java.util Base64)))

(defn- send-json [^HttpExchange exchange status data]
  (let [bytes (.getBytes (json/generate-string data) StandardCharsets/UTF_8)]
    (.set (.getResponseHeaders exchange) "Content-Type" "application/json")
    (.sendResponseHeaders exchange status (alength bytes))
    (with-open [out (.getResponseBody exchange)]
      (.write out bytes))))

(defn- start-fake-server [handler]
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server "/" (reify HttpHandler
                                 (handle [_ exchange]
                                   (try
                                     (handler exchange)
                                     (finally (.close exchange))))))
    (.start server)
    {:server server
     :base-url (str "http://127.0.0.1:" (.getPort (.getAddress server)) )}))

(defn- stop-server [server]
  (.stop ^HttpServer server 0))

(defn- temp-token-dir []
  (.toFile (Files/createTempDirectory "qbo-client-test"
                                      (make-array FileAttribute 0))))

(deftest refresh-access-token-rotates-and-persists
  (let [dir (temp-token-dir)
        token-path (str dir "/qbo-token.edn")
        _ (token-store/write-refresh-token! token-path "refresh-old")
        expected-auth (str "Basic "
                           (.encodeToString (Base64/getEncoder)
                                            (.getBytes "dummy-id:dummy-secret"
                                                       StandardCharsets/UTF_8)))
        seen (atom {})
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (swap! seen assoc :method (.getRequestMethod exchange)
                  :auth (.getFirst (.getRequestHeaders exchange) "Authorization")
                  :body (slurp (.getRequestBody exchange)))
           (send-json exchange 200
                      {:access_token "access-new"
                       :refresh_token "refresh-new"
                       :expires_in 3600
                       :x_refresh_token_expires_in 8726400
                       :token_type "bearer"})))]
    (try
      (let [config {:client-id "dummy-id"
                    :client-secret "dummy-secret"
                    :realm-id "realm-1"
                    :token-url (str base-url "/token")}
            result (client/refresh-access-token! config token-path)]
        (is (= "POST" (:method @seen)))
        (is (= expected-auth (:auth @seen)))
        (is (re-find #"grant_type=refresh_token" (:body @seen)))
        (is (re-find #"refresh_token=refresh-old" (:body @seen)))
        (is (= "access-new" (:access-token result)))
        (is (= 3600 (:expires-in result)))
        (is (not (contains? result :refresh-token)))
        (is (= "refresh-new" (token-store/read-refresh-token token-path))))
      (finally
        (stop-server server)))))

(deftest get-json-uses-bearer-and-query-params
  (let [seen (atom {})
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (swap! seen assoc :method (.getRequestMethod exchange)
                  :uri (str (.getRequestURI exchange))
                  :auth (.getFirst (.getRequestHeaders exchange) "Authorization"))
           (send-json exchange 200 {:ReportName "TrialBalance"})))]
    (try
      (let [config {:realm-id "realm-1" :base-url base-url}
            body (client/get-json config "access-token-1"
                                  "/reports/TrialBalance"
                                  {:start_date "2026-11-01"
                                   :end_date "2026-11-30"})]
        (is (= "GET" (:method @seen)))
        (is (= "Bearer access-token-1" (:auth @seen)))
        (is (re-find #"/v3/company/realm-1/reports/TrialBalance" (:uri @seen)))
        (is (re-find #"start_date=2026-11-01" (:uri @seen)))
        (is (re-find #"end_date=2026-11-30" (:uri @seen)))
        (is (= "TrialBalance" (:ReportName body))))
      (finally
        (stop-server server)))))

(deftest errors-do-not-include-token-or-secret
  (let [{:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (send-json exchange 401 {:error "unauthorized"})))]
    (try
      (let [config {:client-id "dummy-id"
                    :client-secret "dummy-secret"
                    :realm-id "realm-1"}
            ex (try
                 (client/get-json (assoc config :base-url base-url)
                                  "secret-access-token"
                                  "/reports/TrialBalance"
                                  {})
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= 401 (:status (ex-data ex))))
        (is (not (re-find #"secret-access-token" (str ex)))))
      (finally
        (stop-server server)))))

(deftest load-config-reads-required-fields
  (let [dir (temp-token-dir)
        path (str dir "/qbo.edn")]
    (spit path (pr-str {:client-id "id" :client-secret "secret" :realm-id "realm"}))
    (let [config (client/load-config path)]
      (is (= "id" (:client-id config)))
      (is (= "realm" (:realm-id config)))
      (is (= client/default-token-url (:token-url config))))
    (spit path (pr-str {:client-id "id"}))
    (is (thrown? clojure.lang.ExceptionInfo (client/load-config path)))))
