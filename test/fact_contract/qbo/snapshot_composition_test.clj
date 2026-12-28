(ns fact-contract.qbo.snapshot-composition-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is]]
   [fact-contract.qbo.adapter.snapshot :as adapter-snapshot]
   [fact-contract.statement-figure :as sf]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))
(def tenant (:accounting-tenant fixture))

(def normalized (adapter-snapshot/normalize-snapshot fixture))

(def fsli-definitions
  {"Trade receivables"
   {:fsli "Trade receivables"
    :classification :asset
    :normal-balance :debit
    :presentation-sign :positive}
   "Accounts Payable"
   {:fsli "Accounts Payable"
    :classification :liability
    :normal-balance :credit
    :presentation-sign :positive}})

(defn- compose-figure [fsli account-id value reported-balance]
  (let [account-key [:quickbooks tenant account-id]]
    (sf/compose-statement-figure
     {:statement-figure {:accounting-system :quickbooks
                         :accounting-tenant tenant
                         :statement-type :balance-sheet
                         :fsli fsli
                         :as-of "2026-11-30"
                         :value value}
      :fsli-definitions fsli-definitions
      :ledger-account-keys #{account-key}
      :accounts (:accounts normalized)
      :entries (:entries normalized)
      :opening-account-balances (:opening-account-balances normalized)
      :expected-account-population #{account-key}
      :reported-account-balances {account-key reported-balance}})))

(deftest fixture-accounts-receivable-composes-closing-balance
  (let [result (compose-figure "Trade receivables" "84" 5281.52M 5281.52M)
        checks (:checks result)]
    (is (= :composed (:status result)))
    (is (= 3542.52M (:entries-total result)))
    (is (= 1739.00M (:opening-total result)))
    (is (= 5281.52M (:closing-total result)))
    (is (= 5281.52M (:presentation-closing-total result)))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :pass (get-in checks [:completeness :status])))
    (is (= 5281.52M (get-in result [:account-compositions 0 :closing-balance])))))

(deftest fixture-accounts-payable-composes-with-credit-normal-sign
  (let [result (compose-figure "Accounts Payable" "33" 1602.67M -1602.67M)
        checks (:checks result)]
    (is (= :composed (:status result)))
    (is (= -1209.73M (:entries-total result)))
    (is (= -392.94M (:opening-total result)))
    (is (= -1602.67M (:closing-total result)))
    (is (= 1602.67M (:presentation-closing-total result)))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :pass (get-in checks [:completeness :status])))))
