(ns fact-contract.adapters.qbo.report-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.adapters.qbo.report :as qbo-report]
   [fact-contract.core.fixtures :as fx]))

(defn- fixture []
  (-> (io/resource "fixtures/qbo-trial-balance-report.edn") slurp edn/read-string))

(deftest trial-balance-report-extracts-account-rows
  (let [report (fixture)
        rows (qbo-report/trial-balance-rows report)]
    (is (= 2 (count rows)))
    (is (= {:account-id "35"
            :account-name "Checking"
            :debit "2101.00"
            :credit "0.00"}
           (first rows)))
    (is (= {:account-id "40"
            :account-name "Accounts Payable"
            :debit "0.00"
            :credit "500.00"}
           (second rows)))))

(deftest trial-balance-snapshot-feeds-adapter
  (let [report (fixture)
        snapshot (qbo-report/trial-balance-snapshot
                  report
                  {:snapshot-id "snap-tb-2026-11"
                   :captured-at "2026-12-30T00:00:00Z"
                   :realm-id "realm-1"})
        checking-row (first (get-in snapshot [:trial-balance :rows]))
        node (qbo/trial-balance-account-node
              {:snapshot snapshot
               :row checking-row
               :scope fx/scope
               :claim-id "checking-balance"})]
    (is (= "snap-tb-2026-11" (:snapshot-id snapshot)))
    (is (= "realm-1" (:realm-id snapshot)))
    (is (= 2101.00M (get-in node [:claim-node/claim :claim/value])))
    (is (= "snap-tb-2026-11"
           (get-in node [:claim-node/basis :basis/evidence-refs 0
                         :evidence/locator :snapshot-id])))))

(deftest trial-balance-report-rejects-malformed-shapes
  (is (thrown? clojure.lang.ExceptionInfo
               (qbo-report/trial-balance-rows {})))
  (is (thrown? clojure.lang.ExceptionInfo
               (qbo-report/trial-balance-rows
                {:Rows {:Row [{:ColData [{:value "Checking"}]}]}})))
  (is (thrown? clojure.lang.ExceptionInfo
               (qbo-report/trial-balance-snapshot
                (fixture)
                {:captured-at "2026-12-30T00:00:00Z"}))))
