(ns fact-contract.qbo.schema-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.qbo.report :as report]
   [fact-contract.qbo.schema :as qbo-schema]))

(deftest qbo-source-system
  (is (= :quickbooks qbo-schema/source-system)))

(deftest qbo-source-shape
  (is (s/valid? :fact-contract.qbo.schema/source
                {:source-system :quickbooks
                 :source-tenant "sandbox"
                 :source-record-type :journal-entry
                 :source-record-id "7"}))
  (is (not (s/valid? :fact-contract.qbo.schema/source
                     {:source-system :xero
                      :source-tenant "org-123"
                      :source-record-type :invoice
                      :source-record-id "7"})))
  (is (not (s/valid? :fact-contract.qbo.schema/source
                     {:source-system :quickbooks
                      :source-tenant "sandbox"
                      :source-record-type :not-a-qbo-type
                      :source-record-id "7"}))))

(deftest report-source-record-types-are-qbo-types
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
      (is (s/valid? :fact-contract.qbo.schema/source-record-type
                    (:source-record-type
                     (report/source-query-for-gl-row
                      {:transaction-type t})))))))
