(ns fact-contract.core.claim-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]))

(def scope
  {:entity "sandbox"
   :statement :balance-sheet
   :figure "Cash"
   :as-of "2026-11-30"})

(defn- make-claim
  ([id value] (make-claim id value scope :recorded-composition))
  ([id value scope] (make-claim id value scope :recorded-composition))
  ([id value scope assertion]
   (claim/claim
    {:id id
     :label id
     :value value
     :owner :management
     :assertion assertion
     :scope scope
     :provenance :management-report
     :version "2026-11"})))

(defn- ev-ref
  ([record-id] (ev-ref "fixture" record-id :internal))
  ([source record-id] (ev-ref source record-id :internal))
  ([source record-id source-tier]
   (claim/evidence-ref
    {:source (keyword source)
     :source-tier source-tier
     :record-type :source-record
     :record-id record-id
     :captured-at "2026-12-29T00:00:00Z"
     :content-hash (str "hash-" record-id)})))

(def rule
  (claim/rule {:id :composition/sum
               :version "rule-v1"}))

(def finding
  (claim/finding {:type :mismatch
                  :message "GL total does not match reported figure"
                  :evidence-refs [(ev-ref "gl-1")]}))

(deftest claim-basic-shape
  (let [c (make-claim "cash" 2901.00M)]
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
                   :scope scope
                   :provenance :management-report}))))
  (testing "missing assertion"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/claim
                  {:id "cash"
                   :label "Cash"
                   :value 2901.00M
                   :owner :management
                   :scope scope
                   :provenance :management-report
                   :version "2026-11"}))))
  (testing "assertion must be from the explicit assertion set"
    (is (thrown? clojure.lang.ExceptionInfo
                 (make-claim "cash" 2901.00M scope :made-up-assertion)))))

(deftest assertion-distinguishes-same-value-claims
  (let [recorded (make-claim "cash-recorded" 2901.00M scope :recorded-composition)
        exists (make-claim "cash-exists" 2901.00M scope :existence)]
    (is (= (:claim/value recorded) (:claim/value exists)))
    (is (not= (:claim/assertion recorded) (:claim/assertion exists)))
    (is (= :existence (:claim/assertion exists)))))

(deftest mapping-claim-can-carry-a-set-value
  (let [c (make-claim "cash-accounts" #{:checking :savings})
        n (claim/evidenced-node c [(ev-ref "mapping-1")])]
    (is (s/valid? ::claim/claim c))
    (is (= #{:checking :savings} (:claim/value c)))
    (is (= :evidenced (claim/basis-kind n)))))

(deftest evidence-ref-shape
  (let [r (ev-ref "42")]
    (is (s/valid? ::claim/evidence-ref r))
    (is (= :fixture (:evidence/source r)))
    (is (= :internal (:evidence/source-tier r)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidence-ref
                  {:source :fixture
                   :record-type :journal-entry}))))
  (testing "source tier is explicit"
    (let [bank (ev-ref "bank" "stmt-line-1" :external)]
      (is (= :bank (:evidence/source bank)))
      (is (= :external (:evidence/source-tier bank)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (claim/evidence-ref
                    {:source :bank
                     :record-type :bank-transaction
                     :record-id "stmt-line-1"}))))))

(deftest evidenced-node-shape
  (let [n (claim/evidenced-node (make-claim "cash" 2901.00M) [(ev-ref "cash-line")])]
    (is (s/valid? ::claim/claim-node n))
    (is (= :evidenced (claim/basis-kind n)))
    (is (= 1 (count (get-in n [:claim-node/basis :basis/evidence-refs]))))))

(deftest composed-and-compared-node-shapes
  (let [a (claim/evidenced-node (make-claim "checking" 2101.00M) [(ev-ref "checking-gl")])
        b (claim/evidenced-node (make-claim "savings" 800.00M) [(ev-ref "savings-gl")])
        composed (claim/composed-node (make-claim "cash" 2901.00M) rule [a b])
        ledger (claim/evidenced-node (make-claim "ledger-cash" 2901.00M) [(ev-ref "ledger-35")])
        bank (claim/evidenced-node (make-claim "bank-cash" 2901.00M) [(ev-ref "bank-acct")])
        compared (claim/compared-node (make-claim "proof-of-cash" 0M) rule ledger bank)]
    (is (s/valid? ::claim/claim-node composed))
    (is (= :composed (claim/basis-kind composed)))
    (is (s/valid? ::claim/claim-node compared))
    (is (= :compared (claim/basis-kind compared)))))

(deftest unknown-and-exception-constructors
  (let [unknown (claim/unknown-node (make-claim "mapping" nil) :missing-mapping)
        exception (claim/exception-node (make-claim "total" 100M) finding)]
    (is (s/valid? ::claim/claim-node unknown))
    (is (s/valid? ::claim/claim-node exception))
    (is (= :unknown (claim/basis-kind unknown)))
    (is (= :exception (claim/basis-kind exception)))))

(deftest invalid-branch-shapes-are-rejected
  (testing "composed needs at least one child"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/composed-node (make-claim "total" 10M) rule []))))
  (testing "supported claim needs a non-nil value"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidenced-node (make-claim "missing-value" nil) [(ev-ref "x")]))))
  (testing "branch keys are closed"
    (let [n (claim/evidenced-node (make-claim "cash" 1M) [(ev-ref "x")])]
      (is (not (s/valid? ::claim/claim-node (assoc n :extra true))))
      (is (not (s/valid? ::claim/claim-node
                         (assoc-in n [:claim-node/basis :basis/extra] 1))))))
  (testing "evidenced refs must be non-empty"
    (is (thrown? clojure.lang.ExceptionInfo
                 (claim/evidenced-node (make-claim "cash" 1M) [])))))
