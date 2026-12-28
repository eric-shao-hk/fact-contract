(ns fact-contract.qbo.adapter.general-ledger-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter.account :as account]
   [fact-contract.qbo.adapter.general-ledger :as general-ledger]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))
(def tenant (:accounting-tenant fixture))

(defn- data-row [date transaction-type transaction-id amount]
  {:type "Data"
   :ColData [{:value date}
             {:value transaction-type :id transaction-id}
             {:value ""}
             {:value "Vendor"}
             {:value ""}
             {:value "Counter Account"}
             {:value amount}]})

(defn- section [account-id label rows]
  {:type "Section"
   :Header {:ColData [{:value label :id account-id}]}
   :Rows {:Row rows}})

(defn- raw-gl [& sections]
  {:Rows {:Row sections}})

(defn- normalize [gl account-normal-balances]
  (general-ledger/general-ledger->entries
   gl account-normal-balances :quickbooks "sandbox"))

(deftest bill-rows-normalize-to-balanced-entry
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Bill" "b1" "100.00")])
            (section "33" "Accounts Payable" [(data-row "2025-12-20" "Bill" "b1" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"6000" :debit "33" :credit})
        entry (first entries)]
    (is (empty? exceptions))
    (is (= 1 (count entries)))
    (is (= {:accounting-system :quickbooks
            :accounting-tenant "sandbox"
            :accounting-record-type :bill
            :accounting-record-id "b1"}
           (:accounting-record-ref entry)))
    (is (= "2025-12-20" (:txn-date entry)))
    (is (= [{:line-id "gl-line-1"
             :account-id "6000"
             :posting-type :debit
             :amount 100.00M}
            {:line-id "gl-line-2"
             :account-id "33"
             :posting-type :credit
             :amount 100.00M}]
           (:entry-lines entry)))
    (is (:accepted? (domain/accept-entry entry)))))

(deftest credit-normal-and-negative-amounts-convert-to-debit-credit
  (let [gl (raw-gl
            (section "35" "Checking" [(data-row "2025-12-21" "Payment" "p1" "-50.00")])
            (section "43" "Loan Payable" [(data-row "2025-12-21" "Payment" "p1" "-50.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"35" :debit "43" :credit})
        lines (:entry-lines (first entries))]
    (is (empty? exceptions))
    (is (= {"35" :credit, "43" :debit}
           (into {} (map (juxt :account-id :posting-type)) lines)))
    (is (every? #(= 50.00M (:amount %)) lines))))

(deftest unbalanced-group-is-exception
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Bill" "b1" "100.00")])
            (section "33" "Accounts Payable" [(data-row "2025-12-20" "Bill" "b1" "90.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"6000" :debit "33" :credit})]
    (is (empty? entries))
    (is (= [{:type :unbalanced-gl-transaction
             :gl-transaction-type "Bill"
             :transaction-id "b1"
             :debits 100.00M
             :credits 90.00M}]
           exceptions))))

(deftest unknown-transaction-type-is-exception
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Mystery" "x1" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"6000" :debit})]
    (is (empty? entries))
    (is (= [{:type :unknown-transaction-type
             :gl-transaction-type "Mystery"
             :transaction-id "x1"}]
           exceptions))))

(deftest missing-account-classification-is-exception
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Bill" "b1" "100.00")])
            (section "33" "Accounts Payable" [(data-row "2025-12-20" "Bill" "b1" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"33" :credit})]
    (is (empty? entries))
    (is (= [{:type :missing-account-classification
             :gl-transaction-type "Bill"
             :transaction-id "b1"
             :account-id "6000"
             :row-index 0}]
           exceptions))))

(deftest missing-account-id-is-exception
  (let [gl (raw-gl
            (section nil "Unlabeled" [(data-row "2025-12-20" "Bill" "b1" "100.00")])
            (section "33" "Accounts Payable" [(data-row "2025-12-20" "Bill" "b1" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"33" :credit})]
    (is (empty? entries))
    (is (= [{:type :missing-account-id
             :gl-transaction-type "Bill"
             :transaction-id "b1"
             :row-index 0}]
           exceptions))))

(deftest mixed-date-group-is-exception
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Bill" "b1" "100.00")])
            (section "33" "Accounts Payable" [(data-row "2025-12-21" "Bill" "b1" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"6000" :debit "33" :credit})]
    (is (empty? entries))
    (is (= [{:type :mixed-transaction-dates
             :gl-transaction-type "Bill"
             :transaction-id "b1"
             :dates ["2025-12-20" "2025-12-21"]}]
           exceptions))))

(deftest too-few-posting-lines-is-exception
  (let [gl (raw-gl
            (section "6000" "Rent" [(data-row "2025-12-20" "Bill" "solo" "100.00")]))
        {:keys [entries exceptions]}
        (normalize gl {"6000" :debit})]
    (is (empty? entries))
    (is (= [{:type :too-few-posting-lines
             :gl-transaction-type "Bill"
             :transaction-id "solo"
             :posting-count 1}]
           exceptions))))

(deftest fixture-general-ledger-normalizes-to-balance-entries
  (let [raw-accounts (get-in fixture [:raw :accounts :QueryResponse :Account])
        raw-gl (get-in fixture [:raw :general-ledger])
        normal-balances (account/normal-balances raw-accounts)
        {:keys [entries opening-account-balances exceptions]}
        (general-ledger/general-ledger->entries
         raw-gl normal-balances :quickbooks tenant)]
    (is (= 91 (count entries)))
    (is (= 23 (count opening-account-balances)))
    (is (= 1739.00M (get opening-account-balances [:quickbooks tenant "84"])))
    (is (= -392.94M (get opening-account-balances [:quickbooks tenant "33"])))
    (is (= 4490.76M (get opening-account-balances [:quickbooks tenant "35"])))
    (is (= 687.15M (get opening-account-balances [:quickbooks tenant "4"])))
    (is (= -5000.00M (get opening-account-balances [:quickbooks tenant "34"])))
    (is (= [{:type :too-few-posting-lines
             :gl-transaction-type "Payment"
             :transaction-id "74"
             :posting-count 0}]
           exceptions))
    (is (= 238 (reduce + (map (comp count :entry-lines) entries))))
    (is (every? #(s/valid? ::domain/entry %) entries))
    (is (every? #(:accepted? (domain/accept-entry %)) entries))
    (is (every? (fn [entry]
                  (let [lines (:entry-lines entry)
                        debits (reduce + 0M (map :amount
                                                 (filter #(= :debit (:posting-type %)) lines)))
                        credits (reduce + 0M (map :amount
                                                  (filter #(= :credit (:posting-type %)) lines)))]
                    (= debits credits)))
                entries))
    (is (some #(= :manual-journal-entry
                  (get-in % [:accounting-record-ref :accounting-record-type]))
              entries))
    (is (not-any? #(= "Beginning Balance" (:txn-date %)) entries))))
