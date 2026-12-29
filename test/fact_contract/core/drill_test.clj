(ns fact-contract.core.drill-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]
   [fact-contract.core.fixtures :as fx]))

(deftest evidenced-node-is-supported
  (let [n (claim/evidenced-node (fx/make-claim "cash" 2901.00M) [(fx/ev-ref "cash-line")])]
    (is (= :supported (drill/status n)))
    (is (drill/supported? n))
    (is (= 1 (count (drill/evidence-refs n))))))

(deftest composed-node-propagates-status-and-collects-evidence
  (let [a (claim/evidenced-node (fx/make-claim "checking" 2101.00M) [(fx/ev-ref "checking-gl")])
        b (claim/evidenced-node (fx/make-claim "savings" 800.00M) [(fx/ev-ref "savings-gl")])
        n (claim/composed-node (fx/make-claim "cash" 2901.00M) fx/rule [a b])]
    (is (= :supported (drill/status n)))
    (is (= #{"checking-gl" "savings-gl"}
           (set (map :evidence/record-id (drill/evidence-refs n)))))))

(deftest composed-node-with-unknown-child-is-unknown
  (let [a (claim/unknown-node (fx/make-claim "missing" nil) :missing-evidence)
        b (claim/evidenced-node (fx/make-claim "known" 10M) [(fx/ev-ref "gl-2")])
        n (claim/composed-node (fx/make-claim "total" 10M) fx/rule [a b])]
    (is (= :unknown (drill/status n)))
    (is (not (drill/supported? n)))))

(deftest composed-node-with-exception-child-is-exception
  (let [a (claim/exception-node (fx/make-claim "bad" 10M) fx/finding)
        b (claim/evidenced-node (fx/make-claim "known" 10M) [(fx/ev-ref "gl-2")])
        n (claim/composed-node (fx/make-claim "total" 20M) fx/rule [a b])]
    (is (= :exception (drill/status n)))
    (is (= :exception (claim/basis-kind a)))))

(deftest compared-node-with-unknown-side-is-unknown
  (let [ledger (claim/evidenced-node (fx/make-claim "ledger-cash" 2901.00M) [(fx/ev-ref "ledger-35")])
        bank (claim/unknown-node (fx/make-claim "bank-cash" nil) :missing-bank-evidence)
        n (claim/compared-node (fx/make-claim "proof-of-cash" 0M) fx/rule ledger bank)]
    (is (= :unknown (drill/status n)))
    (is (not (drill/supported? n)))))

(deftest compared-node-with-exception-side-is-exception
  (let [ledger (claim/evidenced-node (fx/make-claim "ledger-cash" 2901.00M) [(fx/ev-ref "ledger-35")])
        bank (claim/exception-node (fx/make-claim "bank-cash" 2801.00M) fx/finding)
        n (claim/compared-node (fx/make-claim "proof-of-cash" 0M) fx/rule ledger bank)]
    (is (= :exception (drill/status n)))
    (is (not (drill/supported? n)))))

(deftest public-operations-reject-invalid-node
  (is (thrown? clojure.lang.ExceptionInfo (drill/status {})))
  (is (thrown? clojure.lang.ExceptionInfo (drill/evidence-refs {}))))

(deftest compared-node-status-and-evidence
  (let [ledger (claim/evidenced-node (fx/make-claim "ledger-cash" 2901.00M) [(fx/ev-ref "ledger-35")])
        bank (claim/evidenced-node (fx/make-claim "bank-cash" 2901.00M) [(fx/ev-ref "bank-acct")])
        n (claim/compared-node (fx/make-claim "proof-of-cash" 0M) fx/rule ledger bank)]
    (is (= :supported (drill/status n)))
    (is (= #{"ledger-35" "bank-acct"}
           (set (map :evidence/record-id (drill/evidence-refs n)))))))

(deftest unknown-and-exception-status-and-evidence
  (let [unknown (claim/unknown-node (fx/make-claim "mapping" nil) :missing-mapping)
        exception (claim/exception-node (fx/make-claim "total" 100M) fx/finding)]
    (is (= :unknown (drill/status unknown)))
    (is (= :exception (drill/status exception)))
    (is (= ["gl-1"] (mapv :evidence/record-id (drill/evidence-refs exception))))))
