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
      (is (some? (report/source-query-for-gl-row
                  {:transaction-type t}))))))

(deftest source-query-for-known-gl-types
  (is (= {:query-entity "Invoice" :source-record-type :invoice}
         (report/source-query-for-gl-row {:transaction-type "Invoice"})))
  (is (= {:query-entity "Payment" :source-record-type :payment}
         (report/source-query-for-gl-row {:transaction-type "Payment"})))
  (is (= {:query-entity "JournalEntry" :source-record-type :journal-entry}
         (report/source-query-for-gl-row {:transaction-type "Journal Entry"})))
  (is (= {:query-entity "Purchase" :source-record-type :purchase}
         (report/source-query-for-gl-row {:transaction-type "Expense"})))
  (is (= {:query-entity "RefundReceipt" :source-record-type :refund-receipt}
         (report/source-query-for-gl-row {:transaction-type "Refund"})))
  (is (= {:query-entity "InventoryAdjustment"
          :source-record-type :inventory-adjustment}
         (report/source-query-for-gl-row {:transaction-type "Inventory Adjust"}))))

(deftest unmapped-gl-type-returns-nil
  (is (nil? (report/source-query-for-gl-row
             {:transaction-type "Unknown Type"}))))
