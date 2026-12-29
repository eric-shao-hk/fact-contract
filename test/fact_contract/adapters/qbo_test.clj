(ns fact-contract.adapters.qbo-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]))

(defn- fixture
  [name]
  (-> (io/resource (str "fixtures/" name))
      slurp
      edn/read-string))

(defn- row
  [snapshot account-id]
  (->> (get-in snapshot [:trial-balance :rows])
       (filter #(= account-id (:account-id %)))
       first))

(deftest trial-balance-asset-row-builds-claim-node
  (let [snapshot (fixture "qbo-trial-balance.edn")
        row (row snapshot "35")
        node (qbo/trial-balance-account-node
              {:snapshot snapshot
               :row row
               :scope fx/scope
               :claim-id "qbo-checking-balance"
               :assertion :recorded-composition})
        claim (get node :claim-node/claim)
        evidence (first (get-in node [:claim-node/basis :basis/evidence-refs]))]
    (is (s/valid? ::claim/claim-node node))
    (is (= "qbo-checking-balance" (:claim/id claim)))
    (is (= 1200.00M (:claim/value claim)))
    (is (= :fact-contract-system (:claim/owner claim)))
    (is (= :recorded-composition (:claim/assertion claim)))
    (is (= :qbo-trial-balance (:claim/provenance claim)))
    (is (= "qbo-trial-balance-v1" (:claim/version claim)))
    (is (= :ledger (:evidence/source evidence)))
    (is (= :internal (:evidence/source-tier evidence)))
    (is (= :qbo-trial-balance-row (:evidence/record-type evidence)))
    (is (= "35" (:evidence/record-id evidence)))
    (is (= "2026-12-30T00:00:00Z" (:evidence/captured-at evidence)))
    (is (= "qbo-snapshot-2026-11-30"
           (get-in evidence [:evidence/locator :snapshot-id])))
    (is (= "35" (get-in evidence [:evidence/locator :account-id])))))

(deftest trial-balance-credit-row-is-debit-negative
  (let [snapshot (fixture "qbo-trial-balance.edn")
        row (row snapshot "40")
        node (qbo/trial-balance-account-node
              {:snapshot snapshot
               :row row
               :scope fx/scope
               :claim-id "qbo-ap-balance"})]
    (is (= -500.00M (get-in node [:claim-node/claim :claim/value])))))

(deftest trial-balance-row-rejects-malformed-input
  (let [snapshot (fixture "qbo-trial-balance.edn")
        row (row snapshot "35")]
    (testing "malformed amount is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/trial-balance-account-node
                    {:snapshot snapshot
                     :row (assoc row :debit "not-a-number")
                     :scope fx/scope
                     :claim-id "bad-amount"}))))
    (testing "missing account id is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/trial-balance-account-node
                    {:snapshot snapshot
                     :row (dissoc row :account-id)
                     :scope fx/scope
                     :claim-id "missing-account"}))))
    (testing "invalid scope is rejected by core claim validation"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/trial-balance-account-node
                    {:snapshot snapshot
                     :row row
                     :scope {:scope/entity "sandbox"}
                     :claim-id "bad-scope"}))))))
