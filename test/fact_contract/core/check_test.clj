(ns fact-contract.core.check-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]))

(defn- composed-cash
  [cash-value]
  (let [checking (claim/evidenced-node (fx/make-claim "checking" 2101.00M)
                                       [(fx/ev-ref "checking-gl")])
        savings (claim/evidenced-node (fx/make-claim "savings" 800.00M)
                                      [(fx/ev-ref "savings-gl")])]
    (claim/composed-node (fx/make-claim "cash" cash-value)
                         fx/rule
                         [checking savings])))

(defn- compared-cash
  [left-value right-value claim-value]
  (let [ledger (claim/evidenced-node (fx/make-claim "ledger-cash" left-value)
                                     [(fx/ev-ref "ledger-35")])
        bank (claim/evidenced-node (fx/make-claim "bank-cash" right-value)
                                   [(fx/ev-ref "bank-acct")])]
    (claim/compared-node (fx/make-claim "proof-of-cash" claim-value)
                         fx/difference-rule
                         ledger
                         bank)))

(deftest composed-sum-check-passes
  (let [result (check/check (composed-cash 2901.00M))]
    (is (s/valid? ::check/check-result result))
    (is (check/passed? result))
    (is (not (check/failed? result)))
    (is (not (check/unknown? result)))
    (is (= :passed (:check/outcome result)))
    (is (= "cash" (:check/claim-id result)))
    (is (= "2026-11" (:check/claim-version result)))
    (is (= #{"hash-checking-gl" "hash-savings-gl"}
           (:check/evidence-version result)))))

(deftest check-result-binds-compared-evidence-version
  (let [result (check/check (compared-cash 2901.00M 2901.00M 0M))]
    (is (= "proof-of-cash" (:check/claim-id result)))
    (is (= "2026-11" (:check/claim-version result)))
    (is (= #{"hash-ledger-35" "hash-bank-acct"}
           (:check/evidence-version result)))))

(deftest composed-sum-check-fails-with-finding
  (let [result (check/check (composed-cash 9999.00M))
        finding (first (:check/findings result))]
    (is (s/valid? ::check/check-result result))
    (is (check/failed? result))
    (is (= :failed (:check/outcome result)))
    (is (= "cash|:composition/sum|rule-v1|mismatch" (:finding/id finding)))
    (is (= :open (:finding/status finding)))
    (is (= :mismatch (:finding/type finding)))
    (is (= fx/rule (:finding/rule finding)))
    (is (string? (:finding/question finding)))
    (is (= 2901.00M (:finding/expected finding)))
    (is (= 9999.00M (:finding/actual finding)))
    (is (= 7098.00M (:finding/difference finding)))
    (is (= #{"checking-gl" "savings-gl"}
           (set (map :evidence/record-id (:finding/evidence-refs finding)))))))

(deftest compared-difference-check-passes
  (let [result (check/check (compared-cash 2901.00M 2901.00M 0M))]
    (is (s/valid? ::check/check-result result))
    (is (check/passed? result))))

(deftest compared-difference-check-fails-with-finding
  (let [result (check/check (compared-cash 2901.00M 2801.00M 0M))
        finding (first (:check/findings result))]
    (is (s/valid? ::check/check-result result))
    (is (check/failed? result))
    (is (= :mismatch (:finding/type finding)))
    (is (= fx/difference-rule (:finding/rule finding)))
    (is (= 100.00M (:finding/expected finding)))
    (is (= 0M (:finding/actual finding)))
    (is (= -100.00M (:finding/difference finding)))
    (is (= #{"ledger-35" "bank-acct"}
           (set (map :evidence/record-id (:finding/evidence-refs finding)))))))

(deftest check-propagates-structural-unknown
  (let [checking (claim/evidenced-node (fx/make-claim "checking" 2101.00M)
                                       [(fx/ev-ref "checking-gl")])
        savings (claim/unknown-node (fx/make-claim "savings" nil)
                                    :missing-gl-posting)
        node (claim/composed-node (fx/make-claim "cash" 2901.00M)
                                  fx/rule
                                  [checking savings])
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :child-unknown (:check/reason result)))
    (is (= fx/rule (:check/rule result)))))

(deftest check-propagates-structural-exception
  (let [checking (claim/evidenced-node (fx/make-claim "checking" 2101.00M)
                                       [(fx/ev-ref "checking-gl")])
        savings (claim/exception-node (fx/make-claim "savings" 800.00M)
                                      fx/finding)
        node (claim/composed-node (fx/make-claim "cash" 2901.00M)
                                  fx/rule
                                  [checking savings])
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :child-exception (:check/reason result)))))

(deftest check-returns-unknown-for-missing-rule-evaluator
  (let [rule (claim/rule {:id :composition/unknown
                          :version "rule-v1"})
        child (claim/evidenced-node (fx/make-claim "cash" 10M)
                                    [(fx/ev-ref "cash-gl")])
        node (claim/composed-node (fx/make-claim "total" 10M) rule [child])
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :missing-rule-evaluator (:check/reason result)))))

(deftest check-returns-unknown-for-non-numeric-values
  (let [child (claim/evidenced-node (fx/make-claim "mapping" #{:checking})
                                    [(fx/ev-ref "mapping-1")])
        node (claim/composed-node (fx/make-claim "mapping-total" 1M)
                                  fx/rule
                                  [child])
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :non-numeric-child-value (:check/reason result)))))

(deftest check-returns-unknown-on-composed-scope-mismatch
  (let [checking (claim/evidenced-node
                  (fx/make-claim "checking" 2101.00M
                                 (assoc fx/scope :scope/as-of "2026-10-31"))
                  [(fx/ev-ref "checking-gl")])
        savings (claim/evidenced-node (fx/make-claim "savings" 800.00M)
                                      [(fx/ev-ref "savings-gl")])
        node (claim/composed-node (fx/make-claim "cash" 2901.00M)
                                  fx/rule
                                  [checking savings])
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :scope-mismatch (:check/reason result)))))

(deftest check-returns-unknown-on-compared-scope-mismatch
  (let [parent-scope (assoc fx/scope :scope/currency :USD)
        ledger (claim/evidenced-node
                (fx/make-claim "ledger-cash" 2901.00M parent-scope)
                [(fx/ev-ref "ledger-35")])
        bank (claim/evidenced-node
              (fx/make-claim "bank-cash" 2901.00M
                             (assoc fx/scope :scope/currency :EUR))
              [(fx/ev-ref "bank-acct")])
        node (claim/compared-node
              (fx/make-claim "proof-of-cash" 0M parent-scope)
              fx/difference-rule
              ledger
              bank)
        result (check/check node)]
    (is (s/valid? ::check/check-result result))
    (is (check/unknown? result))
    (is (= :scope-mismatch (:check/reason result)))))

(deftest check-rejects-non-checkable-or-invalid-node
  (let [leaf (claim/evidenced-node (fx/make-claim "cash" 10M)
                                   [(fx/ev-ref "cash-gl")])]
    (is (false? (check/checkable? leaf)))
    (is (thrown? clojure.lang.ExceptionInfo (check/check leaf)))
    (is (thrown? clojure.lang.ExceptionInfo (check/check {})))))

(deftest checkable-nodes-are-composed-and-compared
  (is (check/checkable? (composed-cash 2901.00M)))
  (is (check/checkable? (compared-cash 2901.00M 2901.00M 0M))))

(deftest check-tree-reports-passing-composed-check
  (let [report (check/check-tree (composed-cash 2901.00M))]
    (is (s/valid? ::check/check-report report))
    (is (= :passed (:check-report/outcome report)))
    (is (= 1 (count (:check-report/results report))))
    (is (= "cash" (:check-report/claim-id report)))))

(deftest check-tree-does-not-hide-child-check-failure
  (let [a (claim/evidenced-node (fx/make-claim "a" 100M) [(fx/ev-ref "a-gl")])
        b (claim/evidenced-node (fx/make-claim "b" 100M) [(fx/ev-ref "b-gl")])
        bad-child (claim/composed-node (fx/make-claim "subtotal" 999M)
                                       fx/rule
                                       [a b])
        parent (claim/composed-node (fx/make-claim "total" 999M)
                                    fx/rule
                                    [bad-child])
        report (check/check-tree parent)]
    (is (s/valid? ::check/check-report report))
    (is (= :failed (:check-report/outcome report)))
    (is (= 2 (count (:check-report/results report))))
    (is (some #(= :passed (:check/outcome %)) (:check-report/results report)))
    (is (some #(= :failed (:check/outcome %)) (:check-report/results report)))))

(deftest check-tree-reports-unknown-and-no-checks
  (let [leaf (claim/evidenced-node (fx/make-claim "cash" 10M)
                                   [(fx/ev-ref "cash-gl")])]
    (is (= :no-checks (:check-report/outcome (check/check-tree leaf)))))
  (let [a (claim/evidenced-node (fx/make-claim "a" 100M) [(fx/ev-ref "a-gl")])
        b (claim/unknown-node (fx/make-claim "b" nil) :missing-gl)
        node (claim/composed-node (fx/make-claim "total" 100M) fx/rule [a b])
        report (check/check-tree node)]
    (is (= :unknown (:check-report/outcome report)))
    (is (every? #(check/unknown? %) (:check-report/results report)))))

(deftest check-tree-rejects-invalid-node
  (is (thrown? clojure.lang.ExceptionInfo (check/check-tree {}))))
