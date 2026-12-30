(ns fact-contract.infra.live-databook
  "Orchestrate read-only QBO/Plaid snapshot fetches into a sandbox-live data book.

  This namespace only wires fetchers to the pure databook builder. Credentials
  and tokens stay in local files and are never printed."
  (:require
   [fact-contract.demo.live-databook :as databook]
   [fact-contract.infra.plaid.fetch :as plaid-fetch]
   [fact-contract.infra.qbo.fetch :as qbo-fetch])
  (:import (java.time Instant)))

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- require-string!
  [value field]
  (when-not (and (string? value) (not-empty value))
    (invalid! (str "Missing " field) {field value}))
  value)

(defn fetch-live-databook
  "Fetch snapshots from QBO/Plaid and build the sandbox-live data book.

  Options:
    :qbo-config-path     required
    :qbo-token-path      required
    :plaid-config-path   required
    :plaid-token-path    required
    :period-start        ISO date (required, QBO TrialBalance)
    :period-end          ISO date (required)
    :captured-at         optional ISO instant string shared by snapshots"
  [{:keys [qbo-config-path qbo-token-path plaid-config-path plaid-token-path
           period-start period-end captured-at]}]
  (require-string! qbo-config-path :qbo-config-path)
  (require-string! qbo-token-path :qbo-token-path)
  (require-string! plaid-config-path :plaid-config-path)
  (require-string! plaid-token-path :plaid-token-path)
  (require-string! period-start :period-start)
  (require-string! period-end :period-end)
  (let [captured (or captured-at (str (Instant/now)))
        qbo-common {:config-path qbo-config-path
                    :token-path qbo-token-path
                    :captured-at captured}
        trial-balance (qbo-fetch/fetch-trial-balance-snapshot
                       (assoc qbo-common
                              :start-date period-start
                              :end-date period-end))
        journal-entries (qbo-fetch/fetch-entity-snapshot
                         (assoc qbo-common :entity "JournalEntry"))
        invoices (qbo-fetch/fetch-entity-snapshot
                  (assoc qbo-common :entity "Invoice"))
        payments (qbo-fetch/fetch-entity-snapshot
                  (assoc qbo-common :entity "Payment"))
        credit-memos (qbo-fetch/fetch-entity-snapshot
                      (assoc qbo-common :entity "CreditMemo"))
        plaid-common {:config-path plaid-config-path
                      :token-path plaid-token-path
                      :captured-at captured}
        plaid-accounts (plaid-fetch/fetch-accounts-snapshot plaid-common)
        plaid-transactions (plaid-fetch/fetch-transactions-snapshot plaid-common)]
    (databook/build-live-databook
     {:trial-balance trial-balance
      :journal-entries journal-entries
      :invoices invoices
      :payments payments
      :credit-memos credit-memos
      :plaid-accounts plaid-accounts
      :plaid-transactions plaid-transactions}
     {:period-end period-end})))
