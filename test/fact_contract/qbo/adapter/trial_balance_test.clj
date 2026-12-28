(ns fact-contract.qbo.adapter.trial-balance-test
  (:require
   [clojure.test :refer [deftest is]]
   [fact-contract.qbo.adapter.trial-balance :as trial-balance]))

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
        (trial-balance/trial-balance->reported-account-balances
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
        (trial-balance/trial-balance->reported-account-balances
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
