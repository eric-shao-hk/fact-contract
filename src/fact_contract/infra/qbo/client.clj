(ns fact-contract.infra.qbo.client
  "Read-only QBO token refresh and HTTP client.

  This namespace handles OAuth refresh-token rotation through the token store
  and read-only GET requests. It never prints credentials, tokens, or response
  bodies in error data."
  (:require
   [cheshire.core :as json]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [fact-contract.infra.qbo.token-store :as token-store])
  (:import
   (java.net URI URLEncoder)
   (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                    HttpResponse$BodyHandlers)
   (java.nio.charset StandardCharsets)
   (java.util Base64)))

(def default-token-url
  "https://oauth.platform.intuit.com/oauth2/v1/tokens/bearer")

(def default-base-url
  "https://sandbox-quickbooks.api.intuit.com")

(defn load-config
  "Read QBO client config from an EDN file. Error data never includes secret
  values."
  [path]
  (let [data (try
               (edn/read-string (slurp path))
               (catch Exception _
                 (throw (ex-info "QBO config file is not valid EDN"
                                 {:path (str path)}))))]
    (doseq [k [:client-id :client-secret :realm-id]]
      (when-not (and (string? (get data k)) (not-empty (get data k)))
        (throw (ex-info "QBO config is missing a required key"
                        {:path (str path) :key k}))))
    (merge {:token-url default-token-url
            :base-url default-base-url}
           (select-keys data [:client-id :client-secret :realm-id
                              :redirect-uri :token-url :base-url]))))

(defn- url-encode
  [value]
  (URLEncoder/encode (str value) "UTF-8"))

(defn- form-encode
  [params]
  (str/join "&"
            (map (fn [[k v]]
                   (str (url-encode (name k)) "=" (url-encode v)))
                 params)))

(defn- basic-auth
  [client-id client-secret]
  (str "Basic "
       (.encodeToString
        (Base64/getEncoder)
        (.getBytes (str client-id ":" client-secret)
                   StandardCharsets/UTF_8))))

(defn post-token-request
  "POST a refresh_token grant and normalize the JSON response."
  [{:keys [client-id client-secret token-url] :or {token-url default-token-url}}
   refresh-token]
  (let [http (HttpClient/newHttpClient)
        request (-> (HttpRequest/newBuilder (URI/create token-url))
                    (.header "Authorization" (basic-auth client-id client-secret))
                    (.header "Content-Type" "application/x-www-form-urlencoded")
                    (.header "Accept" "application/json")
                    (.POST (HttpRequest$BodyPublishers/ofString
                            (form-encode {:grant_type "refresh_token"
                                          :refresh_token refresh-token})
                            StandardCharsets/UTF_8))
                    (.build))
        response (.send http request (HttpResponse$BodyHandlers/ofString))
        status (.statusCode response)]
    (when-not (<= 200 status 299)
      (throw (ex-info "QBO token request failed" {:status status})))
    (let [parsed (try
                   (json/parse-string (.body response) true)
                   (catch Exception _
                     (throw (ex-info "QBO token response is not valid JSON"
                                     {:status status}))))]
      {:access-token (:access_token parsed)
       :refresh-token (:refresh_token parsed)
       :expires-in (:expires_in parsed)
       :refresh-token-expires-in (:x_refresh_token_expires_in parsed)
       :token-type (:token_type parsed)})))

(defn refresh-access-token!
  "Rotate the refresh token under the token-store lock and return the new
  access token metadata without exposing the refresh token."
  ([config token-path]
   (refresh-access-token! config token-path post-token-request))
  ([config token-path post-fn]
   (let [response (token-store/rotate-refresh-token!
                   token-path
                   (fn [current-refresh-token]
                     (post-fn config current-refresh-token)))
         access-token (:access-token response)]
     (when-not (and (string? access-token) (not-empty access-token))
       (throw (ex-info "QBO token refresh response has no access token" {})))
     (select-keys response [:access-token :expires-in :token-type
                            :refresh-token-expires-in]))))

(defn- api-url
  [{:keys [base-url realm-id] :or {base-url default-base-url}}
   path params]
  (str (str/replace base-url #"/$" "")
       "/v3/company/" realm-id path
       (when (seq params)
         (str "?" (form-encode params)))))

(defn get-json
  "Perform a read-only QBO API GET request and parse JSON."
  [config access-token path params]
  (let [http (HttpClient/newHttpClient)
        url (api-url config path params)
        request (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Authorization" (str "Bearer " access-token))
                    (.header "Accept" "application/json")
                    (.GET)
                    (.build))
        response (.send http request (HttpResponse$BodyHandlers/ofString))
        status (.statusCode response)]
    (when-not (<= 200 status 299)
      (throw (ex-info "QBO API request failed" {:status status :path path})))
    (try
      (json/parse-string (.body response) true)
      (catch Exception _
        (throw (ex-info "QBO API response is not valid JSON"
                        {:status status :path path}))))))
