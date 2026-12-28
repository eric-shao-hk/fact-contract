(ns fact-contract.qbo.inference-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.inference :as inference]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))
(def raw-balance-sheet (get-in fixture [:raw :balance-sheet]))
(def tenant (:accounting-tenant fixture))

(defn- figure [fsli]
  {:accounting-system :quickbooks
   :accounting-tenant tenant
   :statement-type :balance-sheet
   :fsli fsli
   :as-of "2026-11-30"
   :value 0M})

(defn- key-for [account-id]
  [:quickbooks tenant account-id])

(deftest infer-accounts-receivable-section
  (let [fig (figure "Accounts Receivable")
        result (inference/infer-balance-sheet-ledger-account-keys
                raw-balance-sheet fig)]
    (is (= :inferred (:status result)))
    (is (= #{(key-for "84")} (:ledger-account-keys result)))
    (is (= [["ASSETS" "Current Assets" "Accounts Receivable"]]
           (:matched-paths result)))
    (is (= {:claim-owner :fact-contract-system
            :claim-scope (domain/statement-figure-key fig)
            :claim-provenance :qbo-inference
            :claim-version "balance-sheet-label-match-v1"}
           (:claim result)))
    (is (s/valid? ::domain/claim-metadata (:claim result)))))

(deftest infer-section-groups-and-leaf-accounts
  (doseq [[fsli expected-ids]
          [["Bank Accounts" #{"35" "36"}]
           ["Other Current Assets" #{"81" "4"}]
           ["Fixed Assets" #{"38"}]
           ["Current Liabilities" #{"33" "41" "89" "90" "43"}]
           ["Accounts Payable" #{"33"}]
           ["Checking" #{"35"}]
           ["Accounts Receivable (A/R)" #{"84"}]]]
    (let [result (inference/infer-balance-sheet-ledger-account-keys
                  raw-balance-sheet (figure fsli))]
      (is (= :inferred (:status result)) fsli)
      (is (= (into #{} (map key-for) expected-ids)
             (:ledger-account-keys result))
          fsli)
      (is (s/valid? ::domain/claim-metadata (:claim result)) fsli))))

(deftest label-match-normalizes-case-and-whitespace
  (let [result (inference/infer-balance-sheet-ledger-account-keys
                raw-balance-sheet (figure "  accounts   receivable  "))]
    (is (= :inferred (:status result)))
    (is (= #{(key-for "84")} (:ledger-account-keys result)))))

(deftest unknown-fsli-is-not-guessed
  (let [result (inference/infer-balance-sheet-ledger-account-keys
                raw-balance-sheet (figure "Trade receivables"))]
    (is (= :unknown (:status result)))
    (is (= :no-matching-qbo-section (:reason result)))
    (is (= "Trade receivables" (:fsli result)))
    (is (not (contains? result :ledger-account-keys)))
    (is (not (contains? result :claim)))
    (is (some #{"Accounts Receivable"} (:candidate-labels result)))
    (is (some #{"Checking"} (:candidate-labels result)))))

(deftest computed-rows-without-account-id-are-not-accounts
  (let [rows (inference/balance-sheet-account-rows raw-balance-sheet)
        names (set (map :account-name rows))]
    (is (not (contains? names "Net Income")))
    (is (some #(and (= "Retained Earnings" (:account-name %))
                    (= "2" (:account-id %))
                    (= 0M (:value %)))
              rows))
    (is (= #{"84"} (set (map :account-id
                             (filter #(= "Accounts Receivable (A/R)"
                                         (:account-name %))
                                     rows)))))
    (is (every? #(seq (:account-id %)) rows))))

(deftest net-income-is-not-inferred-from-computed-row
  (let [result (inference/infer-balance-sheet-ledger-account-keys
                raw-balance-sheet (figure "Net Income"))]
    (is (= :unknown (:status result)))
    (is (= :no-matching-qbo-section (:reason result)))))

(deftest invalid-statement-figure-is-rejected
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid statement-figure"
                        (inference/infer-balance-sheet-ledger-account-keys
                         raw-balance-sheet {:fsli "Accounts Receivable"}))))
