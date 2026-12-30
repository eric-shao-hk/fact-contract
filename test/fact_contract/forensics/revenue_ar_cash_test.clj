(ns fact-contract.forensics.revenue-ar-cash-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.forensics.revenue-ar-cash :as rev-ar-cash]))

(def snapshot
  {:snapshot-id "synthetic-period-snapshot"
   :captured-at "2026-12-30T00:00:00Z"})

(defn- invoice
  [id date amount]
  (qbo/normalize-invoice
   {:snapshot snapshot
    :row {:Id id
          :DocNumber (str "INV-" id)
          :TxnDate date
          :CustomerRef {:value "1" :name "Customer A"}
          :TotalAmt (str amount)
          :Balance (str amount)}}))

(defn- payment
  [id date amount]
  (qbo/normalize-payment
   {:snapshot snapshot
    :row {:Id id
          :TxnDate date
          :CustomerRef {:value "1" :name "Customer A"}
          :TotalAmt (str amount)
          :UnappliedAmt "0.00"
          :LinkedTxn []}}))

(defn- ar-balance
  [period amount]
  {:ar-balance/period period
   :ar-balance/value amount
   :ar-balance/evidence-ref (fx/ev-ref "ledger" (str "ar-" period))})

(deftest period-metrics-aggregates-and-orders-periods
  (let [metrics (rev-ar-cash/period-metrics
                 {:invoices [(invoice "i-2" "2026-10-10" "1300.00")
                             (invoice "i-1" "2026-09-10" "1000.00")
                             (invoice "i-3" "2026-11-10" "1500.00")]
                  :payments [(payment "p-1" "2026-09-20" "950.00")
                             (payment "p-2" "2026-10-20" "1000.00")
                             (payment "p-3" "2026-11-20" "1000.00")]
                  :ar-balances [(ar-balance "2026-11" 1000M)
                                (ar-balance "2026-09" 200M)
                                (ar-balance "2026-10" 500M)]})]
    (is (= ["2026-09" "2026-10" "2026-11"]
           (mapv :period-metric/period metrics)))
    (is (= [1000.00M 1300.00M 1500.00M]
           (mapv :period-metric/revenue metrics)))
    (is (= [950.00M 1000.00M 1000.00M]
           (mapv :period-metric/cash-collected metrics)))
    (is (= [200M 500M 1000M]
           (mapv :period-metric/ar-closing metrics)))))

(deftest divergence-pattern-flags-growing-revenue-ar-and-lagging-cash
  (let [findings (rev-ar-cash/divergence-findings
                  {:invoices [(invoice "i-1" "2026-09-10" "1000.00")
                              (invoice "i-2" "2026-10-10" "1300.00")
                              (invoice "i-3" "2026-11-10" "1500.00")]
                   :payments [(payment "p-1" "2026-09-20" "950.00")
                              (payment "p-2" "2026-10-20" "1000.00")
                              (payment "p-3" "2026-11-20" "1000.00")]
                   :ar-balances [(ar-balance "2026-09" 200M)
                                 (ar-balance "2026-10" 500M)
                                 (ar-balance "2026-11" 1000M)]}
                  {})]
    (is (= 2 (count findings)))
    (let [f (first findings)]
      (is (s/valid? ::claim/finding f))
      (is (= "2026-09->2026-10|:forensics/revenue-ar-cash-divergence|pattern-v1"
             (:finding/id f)))
      (is (= :revenue-ar-cash-divergence (:finding/type f)))
      (is (= :open (:finding/status f)))
      (is (= :forensics/revenue-ar-cash-divergence
             (get-in f [:finding/rule :rule/id])))
      (is (re-find #"Revenue grew 30\.0%" (:finding/message f)))
      (is (re-find #"AR grew 150\.0%" (:finding/message f)))
      (is (re-find #"cash collection ratio fell" (:finding/question f)))
      (is (every? #(s/valid? ::claim/evidence-ref %)
                  (:finding/evidence-refs f))))))

(deftest healthy-growth-does-not-trigger-pattern
  (let [findings (rev-ar-cash/divergence-findings
                  {:invoices [(invoice "i-1" "2026-09-10" "1000.00")
                              (invoice "i-2" "2026-10-10" "1200.00")]
                   :payments [(payment "p-1" "2026-09-20" "950.00")
                              (payment "p-2" "2026-10-20" "1150.00")]
                   :ar-balances [(ar-balance "2026-09" 200M)
                                 (ar-balance "2026-10" 210M)]}
                  {})]
    (is (empty? findings))))

(deftest divergence-pattern-requires-two-periods-and-valid-data
  (let [input {:invoices [(invoice "i-1" "2026-09-10" "1000.00")]
               :payments []
               :ar-balances [(ar-balance "2026-09" 200M)]}]
    (is (empty? (rev-ar-cash/divergence-findings input {}))))
  (testing "AR balance needs evidence ref"
    (is (thrown? clojure.lang.ExceptionInfo
                 (rev-ar-cash/period-metrics
                  {:invoices []
                   :payments []
                   :ar-balances [{:ar-balance/period "2026-09"
                                  :ar-balance/value 200M}]}))))
  (testing "invalid options rejected"
    (is (thrown? clojure.lang.ExceptionInfo
                 (rev-ar-cash/divergence-findings
                  {:invoices [] :payments [] :ar-balances []}
                  {:min-ar-revenue-gap -0.1})))))
