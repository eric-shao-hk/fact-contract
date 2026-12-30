(ns fact-contract.adapters.qbo-invoice-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]))

(defn- fixture []
  (-> (io/resource "fixtures/qbo-invoices.edn") slurp edn/read-string))

(defn- raw-invoice [snapshot id]
  (->> (:invoices snapshot)
       (filter #(= id (:Id %)))
       first))

(deftest normalize-invoice-builds-plain-record
  (let [snapshot (fixture)
        raw (raw-invoice snapshot "1001")
        invoice (qbo/normalize-invoice {:snapshot snapshot :row raw})
        ref (:invoice/evidence-ref invoice)]
    (is (= "1001" (:invoice/id invoice)))
    (is (= "INV-1001" (:invoice/doc-number invoice)))
    (is (= "2026-11-05" (:invoice/txn-date invoice)))
    (is (= "1" (:invoice/customer-id invoice)))
    (is (= "Acme" (:invoice/customer-name invoice)))
    (is (= 1200.00M (:invoice/total invoice)))
    (is (= 1200.00M (:invoice/balance invoice)))
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :ledger (:evidence/source ref)))
    (is (= :internal (:evidence/source-tier ref)))
    (is (= :qbo-invoice (:evidence/record-type ref)))
    (is (= "1001" (:evidence/record-id ref)))
    (is (= "qbo-invoice-snapshot-2026-11-30"
           (get-in ref [:evidence/locator :snapshot-id])))))

(deftest normalize-invoice-rejects-malformed-rows
  (let [snapshot (fixture)
        raw (raw-invoice snapshot "1001")]
    (testing "missing Id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-invoice
                    {:snapshot snapshot :row (dissoc raw :Id)}))))
    (testing "missing TxnDate"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-invoice
                    {:snapshot snapshot :row (dissoc raw :TxnDate)}))))
    (testing "missing customer ref"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-invoice
                    {:snapshot snapshot :row (dissoc raw :CustomerRef)}))))
    (testing "malformed total"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-invoice
                    {:snapshot snapshot
                     :row (assoc raw :TotalAmt "not-a-number")}))))))
