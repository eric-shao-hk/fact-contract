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

(defn normal-balance
  "Return the QBO account's normal balance, or nil when Classification is
  unknown. Cost of Goods Sold accounts use QBO Classification \"Expense\"."
  [raw-account]
  (case (:Classification raw-account)
    ("Asset" "Expense") :debit
    ("Liability" "Equity" "Revenue") :credit
    nil))

(defn normal-balances
  "Map raw QBO Account ids to their :debit / :credit normal balance.
  Accounts with unknown classification are omitted so the GL adapter can
  report them explicitly instead of guessing a posting side."
  [raw-accounts]
  (into {}
        (keep (fn [raw]
                (let [account-normal-balance (normal-balance raw)]
                  (when account-normal-balance
                    [(str (:Id raw)) account-normal-balance]))))
        raw-accounts))
