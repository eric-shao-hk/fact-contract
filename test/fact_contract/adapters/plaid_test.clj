(ns fact-contract.adapters.plaid-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.evidence :as evidence]
   [fact-contract.adapters.plaid :as plaid]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]))

(defn- fixture
  [name]
  (-> (io/resource (str "fixtures/" name))
      slurp
      edn/read-string))

(defn- account-row
  [snapshot account-id]
  (->> (get-in snapshot [:accounts :accounts])
       (filter #(= account-id (:account_id %)))
       first))

(deftest plaid-account-row-builds-current-balance-claim
  (let [snapshot (fixture "plaid-accounts.edn")
        row (account-row snapshot "plaid-checking-1")
        node (plaid/account-balance-node
              {:snapshot snapshot
               :row row
               :scope fx/scope
               :claim-id "plaid-checking-balance"})
        claim (get node :claim-node/claim)
        ev (first (get-in node [:claim-node/basis :basis/evidence-refs]))]
    (is (s/valid? ::claim/claim-node node))
    (is (= "plaid-checking-balance" (:claim/id claim)))
    (is (= 1300.00M (:claim/value claim)))
    (is (= :accuracy (:claim/assertion claim)))
    (is (= :plaid-account-balance (:claim/provenance claim)))
    (is (= "plaid-account-balance-v1" (:claim/version claim)))
    (is (= :bank (:evidence/source ev)))
    (is (= :external (:evidence/source-tier ev)))
    (is (= :plaid-account (:evidence/record-type ev)))
    (is (= "plaid-checking-1" (:evidence/record-id ev)))
    (is (= "2026-12-30T00:00:00Z" (:evidence/captured-at ev)))
    (is (= (evidence/content-hash row) (:evidence/content-hash ev)))
    (is (= {:account-id "plaid-checking-1"
            :balance-kind :current
            :mask "0000"
            :snapshot-id "plaid-snapshot-2026-11-30"}
           (:evidence/locator ev)))))

(deftest plaid-account-row-supports-available-balance
  (let [snapshot (fixture "plaid-accounts.edn")
        row (account-row snapshot "plaid-checking-1")
        node (plaid/account-balance-node
              {:snapshot snapshot
               :row row
               :scope fx/scope
               :claim-id "plaid-checking-available"
               :balance-kind :available
               :assertion :existence})]
    (is (= 1250.00M (get-in node [:claim-node/claim :claim/value])))
    (is (= :existence (get-in node [:claim-node/claim :claim/assertion])))))

(deftest plaid-account-row-rejects-malformed-input
  (let [snapshot (fixture "plaid-accounts.edn")
        row (account-row snapshot "plaid-checking-1")]
    (testing "malformed balance is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/account-balance-node
                    {:snapshot snapshot
                     :row (assoc-in row [:balances :current] "not-a-number")
                     :scope fx/scope
                     :claim-id "bad-balance"}))))
    (testing "missing account id is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/account-balance-node
                    {:snapshot snapshot
                     :row (dissoc row :account_id)
                     :scope fx/scope
                     :claim-id "missing-account"}))))
    (testing "invalid balance kind is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/account-balance-node
                    {:snapshot snapshot
                     :row row
                     :scope fx/scope
                     :claim-id "bad-kind"
                     :balance-kind :ledger}))))
    (testing "invalid scope is rejected"
      (is (thrown? clojure.lang.ExceptionInfo
                   (plaid/account-balance-node
                    {:snapshot snapshot
                     :row row
                     :scope {}
                     :claim-id "bad-scope"}))))))
