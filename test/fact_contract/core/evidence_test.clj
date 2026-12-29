(ns fact-contract.core.evidence-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.evidence :as evidence]
   [fact-contract.core.fixtures :as fx]))

(def requirement
  (evidence/requirement
   {:assertion :existence
    :allowed-tiers #{:external :independent}}))

(def policy
  (evidence/policy
   {:id :dd/default
    :version "policy-v1"
    :requirements {:existence requirement
                   :recorded-composition
                   (evidence/requirement
                    {:assertion :recorded-composition
                     :allowed-tiers #{:internal}})}}))

(defn- existence-node
  [tier record-id]
  (claim/evidenced-node
   (fx/make-claim "cash-exists" 2901.00M fx/scope :existence)
   [(fx/ev-ref "source" record-id tier)]))

(deftest policy-and-requirement-shapes
  (is (s/valid? ::evidence/requirement requirement))
  (is (= 1 (:requirement/min-count requirement)))
  (is (s/valid? ::evidence/policy policy))
  (testing "requirement requires allowed tiers"
    (is (thrown? clojure.lang.ExceptionInfo
                 (evidence/requirement {:assertion :existence
                                        :allowed-tiers #{}}))))
  (testing "policy keys must match requirement assertions"
    (is (thrown? clojure.lang.ExceptionInfo
                 (evidence/policy
                  {:id :bad
                   :version "v1"
                   :requirements {:existence
                                  (evidence/requirement
                                   {:assertion :occurrence
                                    :allowed-tiers #{:external}})}})))))

(deftest internal-ledger-evidence-is-insufficient-for-existence
  (let [node (existence-node :internal "ledger-35")
        result (evidence/check-sufficiency policy node)]
    (is (s/valid? ::evidence/sufficiency-result result))
    (is (evidence/insufficient? result))
    (is (= :insufficient-evidence (:sufficiency/reason result)))
    (is (= "cash-exists" (:sufficiency/claim-id result)))
    (is (= "2026-11" (:sufficiency/claim-version result)))
    (is (= :existence (:sufficiency/assertion result)))
    (is (= #{"hash-ledger-35"} (:sufficiency/evidence-version result)))))

(deftest external-evidence-is-sufficient-for-existence
  (let [node (existence-node :external "bank-stmt-1")
        result (evidence/check-sufficiency policy node)]
    (is (s/valid? ::evidence/sufficiency-result result))
    (is (evidence/sufficient? result))
    (is (= :sufficient (:sufficiency/outcome result)))))

(deftest requirement-min-count-is-enforced
  (let [two-ref-policy (evidence/policy
                        {:id :dd/min-two
                         :version "policy-v1"
                         :requirements
                         {:existence
                          (evidence/requirement
                           {:assertion :existence
                            :allowed-tiers #{:external}
                            :min-count 2})}})
        node (claim/evidenced-node
              (fx/make-claim "cash-exists" 2901.00M fx/scope :existence)
              [(fx/ev-ref "bank" "stmt-1" :external)])]
    (is (evidence/insufficient?
         (evidence/check-sufficiency two-ref-policy node)))))

(deftest missing-requirement-and-missing-evidence-are-unknown
  (let [node (existence-node :external "bank-stmt-1")
        no-req-policy (evidence/policy
                       {:id :dd/none
                        :version "policy-v1"
                        :requirements {}})]
    (is (evidence/unknown?
         (evidence/check-sufficiency no-req-policy node)))
    (is (= :no-requirement
           (:sufficiency/reason
            (evidence/check-sufficiency no-req-policy node)))))
  (let [unknown-node (claim/unknown-node
                      (fx/make-claim "cash-exists" nil fx/scope :existence)
                      :missing-bank-evidence)
        result (evidence/check-sufficiency policy unknown-node)]
    (is (evidence/unknown? result))
    (is (= :missing-evidence (:sufficiency/reason result)))))

(deftest check-sufficiency-rejects-invalid-inputs
  (let [node (existence-node :external "bank-stmt-1")]
    (is (thrown? clojure.lang.ExceptionInfo
                 (evidence/check-sufficiency {:policy/id :bad} node)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (evidence/check-sufficiency policy {})))))
