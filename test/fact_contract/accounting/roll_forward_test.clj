(ns fact-contract.accounting.roll-forward-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.accounting.roll-forward :as roll-forward]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.core.scope :as scope]))

(def period-scope
  (scope/scope
   {:scope/entity "sandbox"
    :scope/statement :balance-sheet
    :scope/figure "Cash"
    :scope/from "2026-11-01"
    :scope/to "2026-11-30"
    :scope/currency :USD}))

(defn- node
  [id value record-id]
  (claim/evidenced-node
   (fx/make-claim id value period-scope)
   [(fx/ev-ref record-id)]))

(defn- side-input
  [closing-value]
  {:id "book-cash"
   :scope period-scope
   :opening (node "opening" 1000.00M "opening-bank-stmt")
   :deposits [(node "deposit-1" 300.00M "deposit-1")
              (node "deposit-2" 200.00M "deposit-2")]
   :withdrawals [(node "withdrawal-1" 100.00M "withdrawal-1")]
   :closing (node "closing" closing-value "closing-bank-stmt")})

(deftest roll-forward-passes-when-closing-matches
  (let [result (roll-forward/roll-forward (side-input 1400.00M))
        report (:roll-forward/check-report result)
        computed (:roll-forward/computed result)
        comparison (:roll-forward/claim result)]
    (is (= :passed (:check-report/outcome report)))
    (is (= 2 (count (:check-report/results report))))
    (is (s/valid? ::check/check-report report))
    (is (s/valid? ::claim/claim-node computed))
    (is (s/valid? ::claim/claim-node comparison))
    (is (= 1400.00M (get-in computed [:claim-node/claim :claim/value])))
    (is (= #{"hash-opening-bank-stmt"
             "hash-deposit-1"
             "hash-deposit-2"
             "hash-withdrawal-1"
             "hash-closing-bank-stmt"}
           (:check-report/evidence-version report)))))

(deftest roll-forward-fails-with-closing-difference
  (let [result (roll-forward/roll-forward (side-input 1300.00M))
        report (:roll-forward/check-report result)
        failed (first (filter check/failed? (:check-report/results report)))
        finding (first (:check/findings failed))]
    (is (= :failed (:check-report/outcome report)))
    (is (s/valid? ::check/check-report report))
    (is (= 1400.00M (:finding/expected finding)))
    (is (= 1300.00M (:finding/actual finding)))
    (is (= -100.00M (:finding/difference finding)))
    (is (= :mismatch (:finding/type finding)))
    (is (string? (:finding/question finding)))
    (is (= 5 (count (:finding/evidence-refs finding))))))

(deftest roll-forward-requires-period-scope-and-compatible-children
  (let [as-of-scope fx/scope
        node-as-of (claim/evidenced-node
                    (fx/make-claim "opening" 1000.00M as-of-scope)
                    [(fx/ev-ref "opening")])]
    (testing "period scope required"
      (is (thrown? clojure.lang.ExceptionInfo
                   (roll-forward/roll-forward
                    (assoc (side-input 1400.00M) :scope as-of-scope)))))
    (testing "child scope must match period scope"
      (is (thrown? clojure.lang.ExceptionInfo
                   (roll-forward/roll-forward
                    (assoc (side-input 1400.00M) :opening node-as-of))))))
  (testing "numeric amounts required"
    (let [bad-node (claim/evidenced-node
                    (fx/make-claim "opening" "1000" period-scope)
                    [(fx/ev-ref "opening")])]
      (is (thrown? clojure.lang.ExceptionInfo
                   (roll-forward/roll-forward
                    (assoc (side-input 1400.00M) :opening bad-node)))))))
