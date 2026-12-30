(ns fact-contract.infra.plaid.client-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.infra.plaid.client :as client])
  (:import
   (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
   (java.net InetSocketAddress)
   (java.nio.charset StandardCharsets)))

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

(defn- config [base-url]
  {:client-id "dummy-client"
   :secret "dummy-secret"
   :env "sandbox"
   :base-url base-url
   :country-codes ["US"]})

(deftest sandbox-token-and-read-only-calls
  (let [seen (atom [])
        {:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (let [path (.getPath (.getRequestURI exchange))
                 body (json/parse-string (slurp (.getRequestBody exchange)) true)]
             (swap! seen conj {:path path :body body})
             (cond
               (= "/sandbox/public_token/create" path)
               (send-json exchange 200 {:public_token "public-1"})

               (= "/item/public_token/exchange" path)
               (send-json exchange 200 {:access_token "access-1"
                                        :item_id "item-1"})

               (= "/accounts/get" path)
               (send-json exchange 200 {:accounts [{:account_id "acc-1"
                                                    :name "Plaid Checking"}]})

               (= "/transactions/sync" path)
               (send-json exchange 200 {:added [] :next_cursor "cursor-2"})

               :else (send-json exchange 404 {:error "not found"})))))]
    (try
      (let [cfg (config base-url)
            public (client/create-sandbox-public-token cfg {})
            exchanged (client/exchange-public-token cfg (:public-token public))
            accounts (client/get-accounts cfg (:access-token exchanged))
            sync (client/sync-transactions cfg (:access-token exchanged) "cursor-1")
            by-path (into {} (map (juxt :path :body)) @seen)]
        (is (= "dummy-client"
               (get-in by-path ["/sandbox/public_token/create" :client_id])))
        (is (= "dummy-secret"
               (get-in by-path ["/sandbox/public_token/create" :secret])))
        (is (= "ins_109508"
               (get-in by-path ["/sandbox/public_token/create" :institution_id])))
        (is (= "public-1"
               (get-in by-path ["/item/public_token/exchange" :public_token])))
        (is (= "access-1"
               (get-in by-path ["/accounts/get" :access_token])))
        (is (= "access-1"
               (get-in by-path ["/transactions/sync" :access_token])))
        (is (= "cursor-1"
               (get-in by-path ["/transactions/sync" :cursor])))
        (is (= "public-1" (:public-token public)))
        (is (= "access-1" (:access-token exchanged)))
        (is (= "item-1" (:item-id exchanged)))
        (is (= "acc-1" (get-in accounts [:accounts 0 :account_id])))
        (is (= "cursor-2" (:next_cursor sync)))
        (is (= 4 (count @seen))))
      (finally
        (stop-server server)))))

(deftest errors-do-not-include-clients-secrets-or-tokens
  (let [{:keys [server base-url]}
        (start-fake-server
         (fn [^HttpExchange exchange]
           (send-json exchange 400 {:error_code "INVALID_INPUT"})))]
    (try
      (let [ex (try
                 (client/get-accounts (config base-url) "secret-access-token")
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= 400 (:status (ex-data ex))))
        (is (= "/accounts/get" (:path (ex-data ex))))
        (is (not (re-find #"secret-access-token|dummy-secret" (str ex)))))
      (finally
        (stop-server server)))))

(deftest load-config-validates-required-fields
  (let [dir (java.io.File. (str (java.nio.file.Files/createTempDirectory
                                 "plaid-client-test"
                                 (make-array java.nio.file.attribute.FileAttribute 0))))]
    (spit (str dir "/plaid.edn")
          (pr-str {:client-id "cid" :secret "sec" :env "sandbox" :country-codes ["US"]}))
    (let [cfg (client/load-config (str dir "/plaid.edn"))]
      (is (= "https://sandbox.plaid.com" (:base-url cfg)))
      (is (= ["US"] (:country-codes cfg))))
    (spit (str dir "/plaid.edn") (pr-str {:client-id "cid" :env "sandbox"}))
    (is (thrown? clojure.lang.ExceptionInfo
                 (client/load-config (str dir "/plaid.edn"))))))
