(ns fact-contract.qbo.schema-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.qbo.report :as report]
   [fact-contract.qbo.schema :as qbo-schema]))

(deftest qbo-accounting-system
  (is (= :quickbooks qbo-schema/accounting-system)))

(deftest qbo-accounting-record-shape
  (is (s/valid? :fact-contract.qbo.schema/accounting-record-ref
                {:accounting-system :quickbooks
                 :accounting-tenant "sandbox"
                 :accounting-record-type :manual-or-adjusting-journal-entry
                 :accounting-record-id "7"}))
  (is (not (s/valid? :fact-contract.qbo.schema/accounting-record-ref
                     {:accounting-system :xero
                      :accounting-tenant "org-123"
                      :accounting-record-type :invoice
                      :accounting-record-id "7"})))
  (is (not (s/valid? :fact-contract.qbo.schema/accounting-record-ref
                     {:accounting-system :quickbooks
                      :accounting-tenant "sandbox"
                      :accounting-record-type :not-a-qbo-type
                      :accounting-record-id "7"}))))

(deftest report-accounting-record-types-are-qbo-types
  (doseq [t ["Bill"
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
              "Sales Receipt"]]
    (testing t
      (is (s/valid? :fact-contract.qbo.schema/accounting-record-type
                    (:accounting-record-type
                     (report/accounting-record-query-for-gl-row
                      {:transaction-type t})))))))
