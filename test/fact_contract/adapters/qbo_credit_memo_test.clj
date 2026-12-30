(ns fact-contract.adapters.qbo-credit-memo-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]))

(defn- fixture []
  (-> (io/resource "fixtures/qbo-credit-memos.edn") slurp edn/read-string))

(defn- raw-credit-memo [snapshot id]
  (->> (:credit-memos snapshot)
       (filter #(= id (:Id %)))
       first))

(deftest normalize-credit-memo-builds-plain-record
  (let [snapshot (fixture)
        raw (raw-credit-memo snapshot "7001")
        cm (qbo/normalize-credit-memo {:snapshot snapshot :row raw})
        ref (:credit-memo/evidence-ref cm)]
    (is (= "7001" (:credit-memo/id cm)))
    (is (= "CM-7001" (:credit-memo/doc-number cm)))
    (is (= "2026-12-03" (:credit-memo/txn-date cm)))
    (is (= "1" (:credit-memo/customer-id cm)))
    (is (= "Acme" (:credit-memo/customer-name cm)))
    (is (= 500.00M (:credit-memo/total cm)))
    (is (= 500.00M (:credit-memo/balance cm)))
    (is (= [{:linked-txn/id "1002" :linked-txn/type :invoice}]
           (:credit-memo/linked-txns cm)))
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :ledger (:evidence/source ref)))
    (is (= :internal (:evidence/source-tier ref)))
    (is (= :qbo-credit-memo (:evidence/record-type ref)))
    (is (= "7001" (:evidence/record-id ref)))
    (is (= "qbo-credit-memo-snapshot-2026-11-30"
           (get-in ref [:evidence/locator :snapshot-id])))))

(deftest normalize-credit-memo-rejects-malformed-rows
  (let [snapshot (fixture)
        raw (raw-credit-memo snapshot "7001")]
    (testing "missing Id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-credit-memo
                    {:snapshot snapshot :row (dissoc raw :Id)}))))
    (testing "missing TxnDate"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-credit-memo
                    {:snapshot snapshot :row (dissoc raw :TxnDate)}))))
    (testing "malformed total"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-credit-memo
                    {:snapshot snapshot :row (assoc raw :TotalAmt "bad")}))))
    (testing "malformed linked transaction"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-credit-memo
                    {:snapshot snapshot :row (assoc raw :LinkedTxn [{:TxnType "Invoice"}])}))))))
