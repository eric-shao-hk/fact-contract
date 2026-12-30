(ns fact-contract.adapters.plaid-transaction-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.plaid :as plaid]
   [fact-contract.core.claim :as claim]))

(defn- fixture []
  (-> (io/resource "fixtures/plaid-transactions.edn") slurp edn/read-string))

(defn- raw-transaction [snapshot id]
  (->> (:transactions snapshot)
       (filter #(= id (:transaction_id %)))
       first))

(deftest normalize-plaid-transaction-keeps-raw-sign-and-flow
  (let [snapshot (fixture)
        out (plaid/normalize-transaction
             {:snapshot snapshot
              :row (raw-transaction snapshot "txn-1001")})
        in (plaid/normalize-transaction
            {:snapshot snapshot
             :row (raw-transaction snapshot "txn-1002")})
        ref (:plaid-transaction/evidence-ref out)]
    (is (= "txn-1001" (:plaid-transaction/id out)))
    (is (= "plaid-checking-1" (:plaid-transaction/account-id out)))
    (is (= "2026-11-05" (:plaid-transaction/date out)))
    (is (= "2026-11-04" (:plaid-transaction/authorized-date out)))
    (is (= "ACME PAYMENT" (:plaid-transaction/name out)))
    (is (= "Acme" (:plaid-transaction/merchant-name out)))
    (is (= 100.00M (:plaid-transaction/amount out)))
    (is (= :outflow (:plaid-transaction/flow out)))
    (is (false? (:plaid-transaction/pending out)))
    (is (= "USD" (:plaid-transaction/currency out)))
    (is (= -250.00M (:plaid-transaction/amount in)))
    (is (= :inflow (:plaid-transaction/flow in)))
    (is (true? (:plaid-transaction/pending in)))
    (is (= "CUSTOMER DEPOSIT" (:plaid-transaction/name in)))
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :bank (:evidence/source ref)))
    (is (= :external (:evidence/source-tier ref)))
    (is (= :plaid-transaction (:evidence/record-type ref)))
    (is (= "txn-1001" (:evidence/record-id ref)))
    (is (= {:transaction-id "txn-1001"
            :account-id "plaid-checking-1"
            :snapshot-id "plaid-transaction-snapshot-2026-11-30"}
           (:evidence/locator ref)))))

(deftest normalize-plaid-transaction-rejects-malformed-rows
  (let [snapshot (fixture)
        raw (raw-transaction snapshot "txn-1001")]
    (testing "missing transaction id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/normalize-transaction
                    {:snapshot snapshot :row (dissoc raw :transaction_id)}))))
    (testing "missing account id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/normalize-transaction
                    {:snapshot snapshot :row (dissoc raw :account_id)}))))
    (testing "malformed amount"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/normalize-transaction
                    {:snapshot snapshot :row (assoc raw :amount "bad")}))))
    (testing "non-boolean pending"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/normalize-transaction
                    {:snapshot snapshot :row (assoc raw :pending "no")}))))))
