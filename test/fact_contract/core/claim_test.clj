(ns fact-contract.core.claim-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]))

(deftest claim-basic-shape
  (let [c (fx/make-claim "cash" 2901.00M)]
    (is (s/valid? ::claim/claim c))
    (is (= :management (:claim/owner c)))
    (is (= :recorded-composition (:claim/assertion c)))
    (is (= 2901.00M (:claim/value c)))))

(deftest claim-requires-complete-metadata
  (testing "missing version"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/claim
                  {:id "cash"
                   :label "Cash"
                   :value 2901.00M
                   :owner :management
                   :assertion :recorded-composition
                   :scope fx/scope
                   :provenance :management-report}))))
  (testing "missing assertion"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/claim
                  {:id "cash"
                   :label "Cash"
                   :value 2901.00M
                   :owner :management
                   :scope fx/scope
                   :provenance :management-report
                   :version "2026-11"}))))
  (testing "assertion must be from the explicit assertion set"
    (is (thrown? clojure.lang.ExceptionInfo
                 (fx/make-claim "cash" 2901.00M fx/scope :made-up-assertion)))))

(deftest assertion-distinguishes-same-value-claims
  (let [recorded (fx/make-claim "cash-recorded" 2901.00M fx/scope :recorded-composition)
        exists (fx/make-claim "cash-exists" 2901.00M fx/scope :existence)]
    (is (= (:claim/value recorded) (:claim/value exists)))
    (is (not= (:claim/assertion recorded) (:claim/assertion exists)))
    (is (= :existence (:claim/assertion exists)))))

(deftest mapping-claim-can-carry-a-set-value
  (let [c (fx/make-claim "cash-accounts" #{:checking :savings})
        n (claim/evidenced-node c [(fx/ev-ref "mapping-1")])]
    (is (s/valid? ::claim/claim c))
    (is (= #{:checking :savings} (:claim/value c)))
    (is (= :evidenced (claim/basis-kind n)))))

(deftest evidence-ref-shape
  (let [r (fx/ev-ref "42")]
    (is (s/valid? ::claim/evidence-ref r))
    (is (= :fixture (:evidence/source r)))
    (is (= :internal (:evidence/source-tier r)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidence-ref
                  {:source :fixture
                   :record-type :journal-entry}))))
  (testing "source tier is explicit"
    (let [bank (fx/ev-ref "bank" "stmt-line-1" :external)]
      (is (= :bank (:evidence/source bank)))
      (is (= :external (:evidence/source-tier bank)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (claim/evidence-ref
                    {:source :bank
                     :record-type :bank-transaction
                     :record-id "stmt-line-1"})))))
  (testing "snapshot identity is required"
    (let [base {:source :fixture
                :source-tier :internal
                :record-type :source-record
                :record-id "42"
                :captured-at "2026-12-29T00:00:00Z"
                :content-hash "hash-42"}]
      (is (thrown? clojure.lang.ExceptionInfo
                   (claim/evidence-ref (dissoc base :captured-at))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (claim/evidence-ref (dissoc base :content-hash))))
      (is (s/valid? ::claim/evidence-ref (claim/evidence-ref base))))))

(deftest evidenced-node-shape
  (let [n (claim/evidenced-node (fx/make-claim "cash" 2901.00M) [(fx/ev-ref "cash-line")])]
    (is (s/valid? ::claim/claim-node n))
    (is (= :evidenced (claim/basis-kind n)))
    (is (= 1 (count (get-in n [:claim-node/basis :basis/evidence-refs]))))))

(deftest composed-and-compared-node-shapes
  (let [a (claim/evidenced-node (fx/make-claim "checking" 2101.00M) [(fx/ev-ref "checking-gl")])
        b (claim/evidenced-node (fx/make-claim "savings" 800.00M) [(fx/ev-ref "savings-gl")])
        composed (claim/composed-node (fx/make-claim "cash" 2901.00M) fx/rule [a b])
        ledger (claim/evidenced-node (fx/make-claim "ledger-cash" 2901.00M) [(fx/ev-ref "ledger-35")])
        bank (claim/evidenced-node (fx/make-claim "bank-cash" 2901.00M) [(fx/ev-ref "bank-acct")])
        compared (claim/compared-node (fx/make-claim "proof-of-cash" 0M) fx/rule ledger bank)]
    (is (s/valid? ::claim/claim-node composed))
    (is (= :composed (claim/basis-kind composed)))
    (is (s/valid? ::claim/claim-node compared))
    (is (= :compared (claim/basis-kind compared)))))

(deftest finding-requires-rule-question-and-evidence
  (let [r (fx/ev-ref "gl-1")
        base {:id "finding-1"
              :type :mismatch
              :message "GL total does not match reported figure"
              :rule fx/rule
              :question "Why does the GL total not match the reported figure?"
              :evidence-refs [r]}]
    (is (s/valid? ::claim/finding (claim/finding base)))
    (is (= :open (:finding/status (claim/finding base))))
    (doseq [k [:id :rule :question :evidence-refs]]
      (is (thrown? clojure.lang.ExceptionInfo
                   (claim/finding (dissoc base k)))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/finding (assoc base :evidence-refs []))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/finding (assoc base :status :invalid))))))

(deftest finding-carries-structured-diagnostics
  (let [f (claim/finding
           {:id "finding-2"
            :type :mismatch
            :message "Cash does not equal checking plus savings"
            :rule fx/rule
            :question "Why does Cash differ from the sum of its accounts?"
            :evidence-refs [(fx/ev-ref "gl-1")]
            :status :answered
            :expected 2901.00M
            :actual 9999.00M
            :difference 7098.00M})]
    (is (s/valid? ::claim/finding f))
    (is (= :answered (:finding/status f)))
    (is (= 2901.00M (:finding/expected f)))
    (is (= 9999.00M (:finding/actual f)))
    (is (= 7098.00M (:finding/difference f)))))

(deftest unknown-and-exception-constructors
  (let [unknown (claim/unknown-node (fx/make-claim "mapping" nil) :missing-mapping)
        exception (claim/exception-node (fx/make-claim "total" 100M) fx/finding)]
    (is (s/valid? ::claim/claim-node unknown))
    (is (s/valid? ::claim/claim-node exception))
    (is (= :unknown (claim/basis-kind unknown)))
    (is (= :exception (claim/basis-kind exception)))))

(deftest invalid-branch-shapes-are-rejected
  (testing "composed needs at least one child"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/composed-node (fx/make-claim "total" 10M) fx/rule []))))
  (testing "supported claim needs a non-nil value"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidenced-node (fx/make-claim "missing-value" nil) [(fx/ev-ref "x")]))))
  (testing "branch keys are closed"
    (let [n (claim/evidenced-node (fx/make-claim "cash" 1M) [(fx/ev-ref "x")])]
      (is (not (s/valid? ::claim/claim-node (assoc n :extra true))))
      (is (not (s/valid? ::claim/claim-node
                         (assoc-in n [:claim-node/basis :basis/extra] 1))))))
  (testing "evidenced refs must be non-empty"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidenced-node (fx/make-claim "cash" 1M) [])))))
