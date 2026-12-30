(ns fact-contract.adapters.qbo-payment-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]))

(defn- fixture []
  (-> (io/resource "fixtures/qbo-payments.edn") slurp edn/read-string))

(defn- raw-payment [snapshot id]
  (->> (:payments snapshot)
       (filter #(= id (:Id %)))
       first))

(deftest normalize-payment-builds-plain-record
  (let [snapshot (fixture)
        raw (raw-payment snapshot "501")
        payment (qbo/normalize-payment {:snapshot snapshot :row raw})
        ref (:payment/evidence-ref payment)]
    (is (= "501" (:payment/id payment)))
    (is (= "2026-11-10" (:payment/txn-date payment)))
    (is (= "1" (:payment/customer-id payment)))
    (is (= "Acme" (:payment/customer-name payment)))
    (is (= 400.00M (:payment/total payment)))
    (is (= 0.00M (:payment/unapplied payment)))
    (is (= [{:linked-txn/id "1001" :linked-txn/type :invoice}]
           (:payment/linked-txns payment)))
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :ledger (:evidence/source ref)))
    (is (= :internal (:evidence/source-tier ref)))
    (is (= :qbo-payment (:evidence/record-type ref)))
    (is (= "501" (:evidence/record-id ref)))
    (is (= "qbo-payment-snapshot-2026-11-30"
           (get-in ref [:evidence/locator :snapshot-id])))))

(deftest normalize-payment-defaults-unapplied-when-absent
  (let [snapshot (fixture)
        raw (raw-payment snapshot "501")
        payment (qbo/normalize-payment
                 {:snapshot snapshot :row (dissoc raw :UnappliedAmt)})]
    (is (= 0M (:payment/unapplied payment)))))

(deftest normalize-payment-rejects-malformed-rows
  (let [snapshot (fixture)
        raw (raw-payment snapshot "501")]
    (testing "missing Id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-payment
                    {:snapshot snapshot :row (dissoc raw :Id)}))))
    (testing "missing payment date"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-payment
                    {:snapshot snapshot :row (dissoc raw :TxnDate)}))))
    (testing "malformed total"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-payment
                    {:snapshot snapshot :row (assoc raw :TotalAmt "bad")}))))
    (testing "malformed linked transaction"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-payment
                    {:snapshot snapshot
                     :row (assoc raw :LinkedTxn [{:TxnType "Invoice"}])}))))))
