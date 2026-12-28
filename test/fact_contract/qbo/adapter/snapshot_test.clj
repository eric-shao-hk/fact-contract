(ns fact-contract.qbo.adapter.snapshot-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter.snapshot :as adapter-snapshot]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))
(def tenant (:accounting-tenant fixture))

(deftest snapshot-accounts-normalize-to-core-accounts
  (let [accounts (adapter-snapshot/snapshot->accounts fixture)
        ar-key [:quickbooks tenant "84"]]
    (is (s/valid? ::domain/accounts accounts))
    (is (= 89 (count accounts)))
    (is (= {:account-id "84"
            :account-name "Accounts Receivable (A/R)"
            :account-type "Accounts Receivable"}
           (get accounts ar-key)))
    (is (every? (fn [[[_ key-tenant _] account]]
                  (and (= tenant key-tenant)
                       (string? (:account-id account))))
                accounts))))

(deftest fixture-trial-balance-normalizes-to-debit-positive-balances
  (let [{:keys [accounts reported-account-balances entries
                opening-account-balances exceptions]}
        (adapter-snapshot/normalize-snapshot fixture)]
    (is (= 46 (count reported-account-balances)))
    (is (= 5281.52M (get reported-account-balances [:quickbooks tenant "84"])))
    (is (= 2101.00M (get reported-account-balances [:quickbooks tenant "35"])))
    (is (= -1602.67M (get reported-account-balances [:quickbooks tenant "33"])))
    (is (= -1477.50M (get reported-account-balances [:quickbooks tenant "45"])))
    (is (zero? (reduce + 0M (vals reported-account-balances))))
    (is (every? #(contains? accounts %) (keys reported-account-balances)))
    (is (= 91 (count entries)))
    (is (= 23 (count opening-account-balances)))
    (is (= 1739.00M (get opening-account-balances [:quickbooks tenant "84"])))
    (is (= -392.94M (get opening-account-balances [:quickbooks tenant "33"])))
    (is (= [{:type :too-few-posting-lines
             :gl-transaction-type "Payment"
             :transaction-id "74"
             :posting-count 0}]
           exceptions))))

(deftest snapshot-entries-come-from-general-ledger
  (let [{:keys [entries opening-account-balances exceptions]}
        (adapter-snapshot/snapshot->entries fixture)]
    (is (= 91 (count entries)))
    (is (= 23 (count opening-account-balances)))
    (is (= 1 (count exceptions)))
    (is (every? #(s/valid? ::domain/entry %) entries))
    (is (every? #(:accepted? (domain/accept-entry %)) entries))))

(deftest invalid-snapshot-is-rejected
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid QBO snapshot"
                        (adapter-snapshot/normalize-snapshot
                         {:snapshot-id "incomplete"}))))
