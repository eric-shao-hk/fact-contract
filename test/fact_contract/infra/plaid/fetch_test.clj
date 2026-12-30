(ns fact-contract.infra.plaid.fetch-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is]]
   [fact-contract.infra.plaid.fetch :as fetch]
   [fact-contract.infra.plaid.token-store :as token-store])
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
  (.toFile (Files/createTempDirectory "plaid-fetch-test"
                                      (make-array FileAttribute 0))))

(deftest fetch-accounts-and-transactions-snapshots
  (let [seen (atom [])
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (let [path (.getPath (.getRequestURI exchange))
                 body (json/parse-string (slurp (.getRequestBody exchange)) true)]
             (swap! seen conj {:path path :body body})
             (cond
               (= "/accounts/get" path)
               (send-json exchange 200
                          {:accounts [{:account_id "acc-1"
                                       :name "Plaid Checking"
                                       :balances {:current 1300.00 :available 1250.00}}]
                           :item {:item_id "item-1"}})

               (= "/transactions/sync" path)
               (send-json exchange 200
                          {:added [{:transaction_id "txn-1"
                                    :account_id "acc-1"
                                    :date "2026-11-05"
                                    :amount 100.00}]
                           :modified []
                           :removed []
                           :next_cursor "cursor-2"
                           :has_more false})

               :else (send-json exchange 404 {:error "not found"})))))
        dir (temp-dir)
        config-path (str dir "/plaid.edn")
        token-path (str dir "/plaid-token.edn")]
    (try
      (spit config-path
            (pr-str {:client-id "cid"
                     :secret "sec"
                     :env "sandbox"
                     :base-url base-url
                     :country-codes ["US"]}))
      (token-store/write-token! token-path "access-1" "item-1")
      (let [accounts-snapshot
            (fetch/fetch-accounts-snapshot
             {:config-path config-path
              :token-path token-path
              :captured-at "2026-12-30T00:00:00Z"
              :snapshot-id "snap-accounts"})
            transactions-snapshot
            (fetch/fetch-transactions-snapshot
             {:config-path config-path
              :token-path token-path
              :captured-at "2026-12-30T00:00:00Z"
              :snapshot-id "snap-transactions"})]
        (is (= "snap-accounts" (:snapshot-id accounts-snapshot)))
        (is (= "item-1" (:item-id accounts-snapshot)))
        (is (= "acc-1" (get-in accounts-snapshot [:accounts :accounts 0 :account_id])))
        (is (= "item-1" (get-in accounts-snapshot [:accounts :item :item_id])))
        (is (= "snap-transactions" (:snapshot-id transactions-snapshot)))
        (is (= "txn-1" (get-in transactions-snapshot [:transactions :added 0 :transaction_id])))
        (is (= "cursor-2" (get-in transactions-snapshot [:transactions :next-cursor])))
        (is (false? (get-in transactions-snapshot [:transactions :has-more])))
        (is (= #{"/accounts/get" "/transactions/sync"}
               (set (map :path @seen))))
        (is (every? #(= "access-1" (:access_token (:body %))) @seen)))
      (finally
        (stop-server server)))))

(deftest fetch-requires-options
  (is (thrown? clojure.lang.ExceptionInfo (fetch/fetch-accounts-snapshot {})))
  (is (thrown? clojure.lang.ExceptionInfo (fetch/fetch-transactions-snapshot {}))))
