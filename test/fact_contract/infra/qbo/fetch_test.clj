(ns fact-contract.infra.qbo.fetch-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.infra.qbo.fetch :as fetch]
   [fact-contract.infra.qbo.token-store :as token-store])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetSocketAddress)
   (java.nio.charset StandardCharsets)
   (java.nio.file Files)
   (java.nio.file.attribute FileAttribute)))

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
     :base-url (str "http://127.0.0.1:" (.getPort (.getAddress server)))}))

(defn- stop-server [server]
  (.stop ^HttpServer server 0))

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "qbo-fetch-test"
                                      (make-array FileAttribute 0))))

(deftest fetch-trial-balance-snapshot-refreshes-fetches-and-parses
  (let [seen (atom {})
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (let [path (.getPath (.getRequestURI exchange))]
             (cond
               (= "/token" path)
               (send-json exchange 200
                          {:access_token "access-1"
                           :refresh_token "refresh-2"
                           :expires_in 3600
                           :token_type "bearer"})

               (= "/v3/company/realm-1/reports/TrialBalance" path)
               (do
                 (swap! seen assoc
                        :auth (.getFirst (.getRequestHeaders exchange) "Authorization")
                        :uri (str (.getRequestURI exchange)))
                 (send-json exchange 200
                            {:Header {:ReportName "TrialBalance"}
                             :Rows {:Row [{:ColData [{:value "Checking" :id "35"}
                                                     {:value "2101.00"}
                                                     {:value ""}]}
                                          {:Summary {:ColData [{:value "TOTAL"}
                                                               {:value "2101.00"}
                                                               {:value "0.00"}]}}]}}))

               :else (send-json exchange 404 {:error "not found"})))))
        dir (temp-dir)
        config-path (str dir "/qbo.edn")
        token-path (str dir "/qbo-token.edn")]
    (try
      (spit config-path
            (pr-str {:client-id "dummy-id"
                     :client-secret "dummy-secret"
                     :realm-id "realm-1"
                     :token-url (str base-url "/token")
                     :base-url base-url}))
      (token-store/write-refresh-token! token-path "refresh-1")
      (let [snapshot (fetch/fetch-trial-balance-snapshot
                      {:config-path config-path
                       :token-path token-path
                       :start-date "2026-11-01"
                       :end-date "2026-11-30"
                       :captured-at "2026-12-30T00:00:00Z"
                       :snapshot-id "snap-1"})]
        (is (= "Bearer access-1" (:auth @seen)))
        (is (re-find #"start_date=2026-11-01" (:uri @seen)))
        (is (re-find #"end_date=2026-11-30" (:uri @seen)))
        (is (= "snap-1" (:snapshot-id snapshot)))
        (is (= "2026-12-30T00:00:00Z" (:captured-at snapshot)))
        (is (= "realm-1" (:realm-id snapshot)))
        (is (= [{:account-id "35"
                 :account-name "Checking"
                 :debit "2101.00"
                 :credit "0.00"}]
               (get-in snapshot [:trial-balance :rows])))
        (is (= "refresh-2" (token-store/read-refresh-token token-path))))
      (finally
        (stop-server server)))))

(deftest fetch-trial-balance-snapshot-requires-options
  (is (thrown? clojure.lang.ExceptionInfo
               (fetch/fetch-trial-balance-snapshot {})))
  (is (thrown? clojure.lang.ExceptionInfo
               (fetch/fetch-trial-balance-snapshot {:config-path "x"}))))

(deftest fetch-entity-snapshot-queries-and-shapes-rows
  (let [seen-uri (atom nil)
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (let [path (.getPath (.getRequestURI exchange))]
             (cond
               (= "/token" path)
               (send-json exchange 200
                          {:access_token "access-q"
                           :refresh_token "refresh-q2"
                           :expires_in 3600
                           :token_type "bearer"})

               (= "/v3/company/realm-1/query" path)
               (do
                 (reset! seen-uri (str (.getRequestURI exchange)))
                 (send-json exchange 200
                            {:QueryResponse
                             {:JournalEntry [{:Id "9001"
                                             :TxnDate "2026-11-28"
                                             :Line []}]
                              :maxResults 1
                              :startPosition 1}}))

               :else (send-json exchange 404 {:error "not found"})))))
        dir (temp-dir)
        config-path (str dir "/qbo.edn")
        token-path (str dir "/qbo-token.edn")]
    (try
      (spit config-path
            (pr-str {:client-id "dummy-id"
                     :client-secret "dummy-secret"
                     :realm-id "realm-1"
                     :token-url (str base-url "/token")
                     :base-url base-url}))
      (token-store/write-refresh-token! token-path "refresh-q1")
      (let [snapshot (fetch/fetch-entity-snapshot
                      {:config-path config-path
                       :token-path token-path
                       :entity "JournalEntry"
                       :max-results 100
                       :captured-at "2026-12-30T00:00:00Z"
                       :snapshot-id "snap-je"})]
        (is (= "snap-je" (:snapshot-id snapshot)))
        (is (= "2026-12-30T00:00:00Z" (:captured-at snapshot)))
        (is (= "realm-1" (:realm-id snapshot)))
        (is (re-find #"query=select\+\*\+from\+JournalEntry\+MAXRESULTS\+100"
                     @seen-uri))
        (is (= [{:Id "9001" :TxnDate "2026-11-28" :Line []}]
               (:journal-entries snapshot)))
        (is (= "refresh-q2" (token-store/read-refresh-token token-path))))
      (testing "unsupported entity is rejected"
        (is (thrown? clojure.lang.ExceptionInfo
                     (fetch/fetch-entity-snapshot
                      {:config-path config-path
                       :token-path token-path
                       :entity "UnknownEntity"}))))
      (finally
        (stop-server server)))))
