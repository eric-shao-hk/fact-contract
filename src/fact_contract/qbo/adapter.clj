(ns fact-contract.qbo.adapter
  (:require
   [clojure.string :as string]
   [fact-contract.qbo.schema :as qbo-schema]))

(defn account->domain
  "Map one raw QBO Account map to a ledger account."
  [raw-account]
  (let [{:keys [Id Name AccountType AcctNum]} raw-account]
    (cond-> {:account-id (str Id)
             :account-name Name
             :account-type AccountType}
      (and AcctNum (not (string/blank? (str AcctNum))))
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

(defn- posting-type->domain [posting-type]
  (case posting-type
    "Debit" :debit
    "Credit" :credit
    (throw (ex-info "Unknown QBO PostingType"
                    {:posting-type posting-type}))))

(defn- line->domain [raw-line]
  (let [{:keys [Id Amount JournalEntryLineDetail]} raw-line
        {:keys [PostingType AccountRef]} JournalEntryLineDetail
        {:keys [value]} AccountRef]
    {:line-id (str Id)
     :account-id (str value)
     :posting-type (posting-type->domain PostingType)
     :amount (bigdec Amount)}))

(defn journal-entry->domain
  "Map one raw QBO JournalEntry map to our domain entry.
   accounting-tenant defaults to \"sandbox\" for sample data."
  ([raw-entry]
   (journal-entry->domain raw-entry "sandbox"))
  ([raw-entry accounting-tenant]
   (let [{:keys [Id TxnDate Line]} raw-entry]
     {:accounting-record-ref {:accounting-system qbo-schema/accounting-system
                          :accounting-tenant accounting-tenant
                          :accounting-record-type :manual-or-adjusting-journal-entry
                          :accounting-record-id (str Id)}
      :txn-date TxnDate
      :entry-lines (mapv line->domain Line)})))
