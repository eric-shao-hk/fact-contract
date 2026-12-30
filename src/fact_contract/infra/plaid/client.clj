(ns fact-contract.infra.plaid.client
  "Read-only Plaid Sandbox/API client.

  Credentials are read from local EDN and sent only to Plaid. Errors carry
  status/path only; they never include client secrets or access tokens."
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str])
  (:import
   (java.net URI)
   (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                    HttpResponse$BodyHandlers)
   (java.nio.charset StandardCharsets)))

(defn- env-name
  [env]
  (cond
    (keyword? env) (name env)
    (string? env) env
    :else (throw (ex-info "Plaid config env must be a keyword or string"
                          {:env env}))))

(defn- default-base-url
  [env]
  (case (env-name env)
    "sandbox" "https://sandbox.plaid.com"
    "development" "https://development.plaid.com"
    "production" "https://production.plaid.com"
    (throw (ex-info "Unsupported Plaid environment" {:env env}))))

(defn load-config
  "Read Plaid config from EDN and validate required keys without exposing
  secrets."
  [path]
  (let [data (try
               (edn/read-string (slurp path))
               (catch Exception _
                 (throw (ex-info "Plaid config file is not valid EDN"
                                 {:path (str path)}))))]
    (doseq [k [:client-id :secret]]
      (when-not (and (string? (get data k)) (not-empty (get data k)))
        (throw (ex-info "Plaid config is missing a required key"
                        {:path (str path) :key k}))))
    (when-not (contains? data :env)
      (throw (ex-info "Plaid config is missing :env" {:path (str path)})))
    (merge {:base-url (default-base-url (:env data))
            :country-codes ["US"]}
           data)))

(defn- post-json
  [config path payload]
  (let [url (str (str/replace (:base-url config) #"/$" "") path)
        body (merge {:client_id (:client-id config)
                     :secret (:secret config)}
                    payload)
        http (HttpClient/newHttpClient)
        request (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Content-Type" "application/json")
                    (.header "Accept" "application/json")
                    (.POST (HttpRequest$BodyPublishers/ofString
                            (json/generate-string body)
                            StandardCharsets/UTF_8))
                    (.build))
        response (.send http request (HttpResponse$BodyHandlers/ofString))
        status (.statusCode response)]
    (when-not (<= 200 status 299)
      (throw (ex-info "Plaid API request failed" {:status status :path path})))
    (try
      (json/parse-string (.body response) true)
      (catch Exception _
        (throw (ex-info "Plaid API response is not valid JSON"
                        {:status status :path path}))))))

(defn create-sandbox-public-token
  "Create a Sandbox public token for an institution (default ins_109508)."
  [config {:keys [institution-id initial-products]
           :or {institution-id "ins_109508"
                initial-products ["transactions"]}}]
  (let [response (post-json config
                            "/sandbox/public_token/create"
                            {:institution_id institution-id
                             :initial_products initial-products})]
    {:public-token (:public_token response)}))

(defn exchange-public-token
  "Exchange a public token for a persistent item access token."
  [config public-token]
  (let [response (post-json config
                            "/item/public_token/exchange"
                            {:public_token public-token})]
    {:access-token (:access_token response)
     :item-id (:item_id response)}))

(defn get-accounts
  "Fetch accounts and balances for an access token."
  [config access-token]
  (post-json config
             "/accounts/get"
             {:access_token access-token}))

(defn sync-transactions
  "Fetch a transactions/sync page, optionally continuing from cursor."
  [config access-token cursor]
  (post-json config
             "/transactions/sync"
             (cond-> {:access_token access-token}
               cursor (assoc :cursor cursor))))
