(ns fact-contract.qbo.session
  (:require
   [fact-contract.qbo.config :as config]
   [fact-contract.qbo.oauth :as oauth]
   [fact-contract.qbo.client :as client]
   [fact-contract.qbo.token-store :as token-store]))

(defn file-store []
  (token-store/file-token-store (config/token-file)))

(defn store-code!
  "Exchange a fresh authorization code for tokens and save the refresh token."
  ([code]
   (store-code! (config/qbo-config) (file-store) code))
  ([cfg store code]
   (let [tokens (oauth/request-tokens cfg code)
         refresh-token (:refresh_token tokens)]
     (when-not refresh-token
       (throw (ex-info "QuickBooks response did not include refresh_token" {})))
     ((:save-tokens! store) {:refresh-token refresh-token})
     {:saved? true})))

(defn access-token
  "Use stored refresh token to get a fresh access token."
  ([] (access-token (config/qbo-config) (file-store)))
  ([cfg store]
   (let [stored ((:get-tokens store))
         refresh-token (:refresh-token stored)]
     (when-not refresh-token
       (throw (ex-info "No refresh token found" {})))
     (let [tokens (oauth/refresh-tokens cfg refresh-token)
           new-refresh-token (:refresh_token tokens)]
       (when new-refresh-token
         ((:save-tokens! store)
          (assoc stored :refresh-token new-refresh-token)))
       (:access_token tokens)))))

(defn query
  "Refresh access token, then run one QuickBooks query."
  ([q] (query (config/qbo-config) (file-store) q))
  ([cfg store q]
   (client/qbo-query cfg (access-token cfg store) q)))

(defn- test-connection [code]
  (store-code! code)
  (query "select * from Account maxresults 20"))

(comment
  (test-connection "code part copied from redirect uri")
  )
