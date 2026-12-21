(ns fact-contract.qbo.client
  (:require [hato.client :as http]))

(defn qbo-query
  [{:keys [realm-id]} access-token query]
  (let [resp (http/get
              (str "https://sandbox-quickbooks.api.intuit.com/v3/company/"
                   realm-id "/query")
              {:query-params {"query" query}
               :accept :json
               :as :json
               :throw-exceptions? false
               :oauth-token access-token})]
    (if (<= 200 (:status resp) 299)
      (:body resp)
      (throw (ex-info "QuickBooks API error"
                      {:status (:status resp)
                       :body (:body resp)})))))
