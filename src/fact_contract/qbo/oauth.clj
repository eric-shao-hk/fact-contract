(ns fact-contract.qbo.oauth
  (:require
   [clojure.string :as str]
   [hato.client :as http])
  (:import
   (java.net URLEncoder)))

(def ^:private authorize-endpoint
  "https://appcenter.intuit.com/connect/oauth2")

(def ^:private token-endpoint
  "https://oauth.platform.intuit.com/oauth2/v1/tokens/bearer")

(defn- url-encode [s]
  (URLEncoder/encode (str s) "UTF-8"))

(defn authorization-url
  [{:keys [client-id redirect-uri scope]} state]
  (let [scope (if (sequential? scope)
                (str/join " " scope)
                scope)]
    (str authorize-endpoint
         "?client_id=" (url-encode client-id)
         "&response_type=code"
         "&scope=" (url-encode scope)
         "&redirect_uri=" (url-encode redirect-uri)
         "&state=" (url-encode state))))

(defn parse-callback [params]
  (let [p (into {} (map (fn [[k v]] [(keyword k) v]) params))]
    {:code (:code p)
     :state (:state p)
     :realm-id (or (:realmId p) (:realm-id p))}))

(defn request-tokens
  "Exchange an authorization code for an access token and refresh token."
  [{:keys [client-id client-secret redirect-uri]} code]
  (let [resp (http/post token-endpoint
                        {:basic-auth {:user client-id
                                      :pass client-secret}
                         :accept :json
                         :as :json
                         :throw-exceptions? false
                         :form-params {:grant_type "authorization_code"
                                       :code code
                                       :redirect_uri redirect-uri}})]
    (if (<= 200 (:status resp) 299)
      (:body resp)
      (throw (ex-info "QuickBooks token exchange failed"
                      {:status (:status resp)
                       :body (:body resp)})))))

(defn refresh-tokens
  "Get a new access token using a refresh token."
  [{:keys [client-id client-secret]} refresh-token]
  (let [resp (http/post token-endpoint
                        {:basic-auth {:user client-id
                                      :pass client-secret}
                         :accept :json
                         :as :json
                         :throw-exceptions? false
                         :form-params {:grant_type "refresh_token"
                                       :refresh_token refresh-token}})]
    (if (<= 200 (:status resp) 299)
      (:body resp)
      (throw (ex-info "QuickBooks token refresh failed"
                      {:status (:status resp)
                       :body (:body resp)})))))
