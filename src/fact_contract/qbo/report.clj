(ns fact-contract.qbo.report
  "QuickBooks Online Reports API helpers and GeneralLedger accounting-record query lookup."
  (:require
   [fact-contract.qbo.config :as config]
   [fact-contract.qbo.session :as session]
   [hato.client :as http]))

(defn fetch-report
  "Fetch a QBO Reports API report for the sandbox company.
   report-name examples: \"GeneralLedger\", \"TrialBalance\",
   \"ProfitAndLoss\", \"BalanceSheet\", \"TransactionList\"."
  ([report-name]
   (fetch-report report-name {}))
  ([report-name params]
   (let [cfg (config/qbo-config)
         token (session/access-token)
         url (str "https://sandbox-quickbooks.api.intuit.com/v3/company/"
                  (:realm-id cfg)
                  "/reports/"
                  report-name)
         resp (http/get url
                        {:query-params params
                         :accept :json
                         :as :json
                         :throw-exceptions? false
                         :oauth-token token})]
     (if (<= 200 (:status resp) 299)
       (:body resp)
       (throw (ex-info "QuickBooks report error"
                       {:report report-name
                        :status (:status resp)
                        :body (:body resp)}))))))

(def ^:private gl-transaction-type->query-entity
  {"Bill" "Bill"
   "Bill Payment (Check)" "BillPayment"
   "Bill Payment (Credit Card)" "BillPayment"
   "Cash Expense" "Purchase"
   "Check" "Purchase"
   "Credit Card Expense" "Purchase"
   "Credit Memo" "CreditMemo"
   "Deposit" "Deposit"
   "Expense" "Purchase"
   "Inventory Adjust" "InventoryAdjustment"
   "Invoice" "Invoice"
   "Journal Entry" "JournalEntry"
   "Payment" "Payment"
   "Refund" "RefundReceipt"
   "Sales Receipt" "SalesReceipt"})

(def ^:private query-entity->accounting-record-type
  {"Bill" :bill
   "BillPayment" :bill-payment
   "CreditMemo" :credit-memo
   "Deposit" :deposit
   "InventoryAdjustment" :inventory-adjustment
   "Invoice" :invoice
   "JournalEntry" :manual-or-adjusting-journal-entry
   "Payment" :payment
   "Purchase" :purchase
   "RefundReceipt" :refund-receipt
   "SalesReceipt" :sales-receipt})

(defn accounting-record-query-for-gl-row
  "For a GeneralLedger posting row from a non-manual QBO transaction
   (Invoice, Payment, Bill, ...), return the QBO entity name and our
   accounting record type needed to fetch its accounting record.
   Returns nil when the transaction type is unmapped."
  [{:keys [transaction-type]}]
  (when-let [query-entity (get gl-transaction-type->query-entity transaction-type)]
    {:query-entity query-entity
     :accounting-record-type (get query-entity->accounting-record-type query-entity)}))
