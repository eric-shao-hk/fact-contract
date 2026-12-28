(ns fact-contract.qbo.normalize-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.normalize :as normalize]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))
(def tenant (:accounting-tenant fixture))

(deftest snapshot-accounts-normalize-to-core-accounts
  (let [accounts (normalize/snapshot->accounts fixture)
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
  (let [{:keys [accounts reported-account-balances exceptions]}
        (normalize/normalize-snapshot fixture)]
    (is (empty? exceptions))
    (is (= 46 (count reported-account-balances)))
    (is (= 5281.52M (get reported-account-balances [:quickbooks tenant "84"])))
    (is (= 2101.00M (get reported-account-balances [:quickbooks tenant "35"])))
    (is (= -1602.67M (get reported-account-balances [:quickbooks tenant "33"])))
    (is (= -1477.50M (get reported-account-balances [:quickbooks tenant "45"])))
    (is (zero? (reduce + 0M (vals reported-account-balances))))
    (is (every? #(contains? accounts %) (keys reported-account-balances)))))

(deftest trial-balance-converts-debit-credit-and-zero-cells
  (let [raw {:Rows {:Row [{:ColData [{:value "Debit" :id "1"} {:value "12.50"} {:value ""}]}
                         {:ColData [{:value "Credit" :id "2"} {:value ""} {:value "7.25"}]}
                         {:ColData [{:value "Zero" :id "3"} {:value ""} {:value ""}]}
                         {:ColData [{:value "Both" :id "4"} {:value "10.00"} {:value "3.00"}]}
                         {:type "Section"
                          :Summary {:ColData [{:value "TOTAL"}
                                              {:value "22.50"}
                                              {:value "10.25"}]}}]}}
        {:keys [reported-account-balances exceptions]}
        (normalize/trial-balance->reported-account-balances
         raw :quickbooks "sandbox")]
    (is (empty? exceptions))
    (is (= {[:quickbooks "sandbox" "1"] 12.50M
            [:quickbooks "sandbox" "2"] -7.25M
            [:quickbooks "sandbox" "3"] 0M
            [:quickbooks "sandbox" "4"] 7.00M}
           reported-account-balances))))

(deftest malformed-and-duplicate-trial-balance-rows-are-exceptions
  (let [raw {:Rows {:Row [{:ColData [{:value "Missing id"} {:value "1.00"} {:value ""}]}
                         {:ColData [{:value "Bad amount" :id "2"} {:value "abc"} {:value ""}]}
                         {:value "No cells"}
                         {:ColData [{:value "Dup A" :id "9"} {:value "1.00"} {:value ""}]}
                         {:ColData [{:value "Dup B" :id "9"} {:value "2.00"} {:value ""}]}]}}
        {:keys [reported-account-balances exceptions]}
        (normalize/trial-balance->reported-account-balances
         raw :quickbooks "sandbox")]
    (is (= {} reported-account-balances))
    (is (= [{:type :invalid-trial-balance-row
             :row-index 0
             :reasons [:missing-account-id]}
            {:type :invalid-trial-balance-row
             :row-index 1
             :reasons [:invalid-amount]}
            {:type :invalid-trial-balance-row
             :row-index 2
             :reasons [:missing-col-data]}
            {:type :duplicate-trial-balance-account
             :ledger-account-key [:quickbooks "sandbox" "9"]
             :row-indexes [3 4]}]
           exceptions))))

(deftest invalid-snapshot-is-rejected
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid QBO snapshot"
                        (normalize/normalize-snapshot {:snapshot-id "incomplete"}))))
