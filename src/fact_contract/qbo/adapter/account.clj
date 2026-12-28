(ns fact-contract.qbo.adapter.account
  "Map QBO Account master records to core accounting accounts."
  (:require
   [fact-contract.qbo.adapter :as adapter]
   [fact-contract.qbo.schema :as qbo-schema]))

(defn account->domain
  "Map one raw QBO Account map to a ledger account."
  [raw-account]
  (let [{:keys [Id Name AccountType AcctNum]} raw-account]
    (cond-> {:account-id (str Id)
             :account-name Name
             :account-type AccountType}
      (not (adapter/blank-value? AcctNum))
      (assoc :account-number (str AcctNum)))))

(defn accounts->domain
  "Map a sequence of raw QBO Accounts to a map keyed by ledger-account-key."
  ([raw-accounts]
   (accounts->domain raw-accounts "sandbox"))
  ([raw-accounts accounting-tenant]
   (->> raw-accounts
        (map (fn [raw]
               (let [{:keys [account-id] :as account} (account->domain raw)]
                 [[qbo-schema/accounting-system accounting-tenant account-id]
                  account])))
        (into {}))))
