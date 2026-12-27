(ns fact-contract.qbo.report-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.qbo.report :as report]))

(def known-gl-types
  ["Bill"
   "Bill Payment (Check)"
   "Bill Payment (Credit Card)"
   "Cash Expense"
   "Check"
   "Credit Card Expense"
   "Credit Memo"
   "Deposit"
   "Expense"
   "Inventory Adjust"
   "Invoice"
   "Journal Entry"
   "Payment"
   "Refund"
   "Sales Receipt"])

(deftest all-known-gl-types-are-mapped
  (doseq [t known-gl-types]
    (testing t
      (is (some? (report/accounting-record-query-for-gl-row
                  {:transaction-type t}))))))

(deftest accounting-record-query-for-known-gl-types
  (is (= {:query-entity "Invoice" :accounting-record-type :invoice}
         (report/accounting-record-query-for-gl-row {:transaction-type "Invoice"})))
  (is (= {:query-entity "Payment" :accounting-record-type :payment}
         (report/accounting-record-query-for-gl-row {:transaction-type "Payment"})))
  (is (= {:query-entity "JournalEntry" :accounting-record-type :manual-or-adjusting-journal-entry}
         (report/accounting-record-query-for-gl-row {:transaction-type "Journal Entry"})))
  (is (= {:query-entity "Purchase" :accounting-record-type :purchase}
         (report/accounting-record-query-for-gl-row {:transaction-type "Expense"})))
  (is (= {:query-entity "RefundReceipt" :accounting-record-type :refund-receipt}
         (report/accounting-record-query-for-gl-row {:transaction-type "Refund"})))
  (is (= {:query-entity "InventoryAdjustment"
          :accounting-record-type :inventory-adjustment}
         (report/accounting-record-query-for-gl-row {:transaction-type "Inventory Adjust"}))))

(deftest unmapped-gl-type-returns-nil
  (is (nil? (report/accounting-record-query-for-gl-row
             {:transaction-type "Unknown Type"}))))
