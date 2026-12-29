(ns fact-contract.accounting.proof-of-cash-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.accounting.proof-of-cash :as poc]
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

(def book-side
  {:opening (node "book-opening" 1000.00M "book-opening")
   :deposits [(node "book-deposit-1" 300.00M "book-deposit-1")]
   :withdrawals [(node "book-withdrawal-1" 100.00M "book-withdrawal-1")]
   :closing (node "book-closing" 1200.00M "book-closing")})

(def bank-side
  {:opening (node "bank-opening" 1000.00M "bank-opening")
   :deposits [(node "bank-deposit-1" 300.00M "bank-deposit-1")]
   :withdrawals []
   :closing (node "bank-closing" 1300.00M "bank-closing")})

(defn- outstanding-check
  []
  {:reconciling-item/type :outstanding-check
   :reconciling-item/effect :add
   :reconciling-item/claim (node "outstanding-check-1" 100.00M "check-100")})

(deftest proof-of-cash-passes-with-reconciling-items
  (let [result (poc/proof-of-cash
                {:id "poc-2026-11"
                 :scope period-scope
                 :book book-side
                 :bank bank-side
                 :reconciling-items [(outstanding-check)]})
        bridge-report (:proof-of-cash/bridge-report result)]
    (is (= :passed (:proof-of-cash/outcome result)))
    (is (= :passed (:check-report/outcome
                    (:roll-forward/check-report (:proof-of-cash/book result)))))
    (is (= :passed (:check-report/outcome
                    (:roll-forward/check-report (:proof-of-cash/bank result)))))
    (is (= :passed (:check-report/outcome bridge-report)))
    (is (= 100.00M (get-in result [:proof-of-cash/adjustments
                                   :claim-node/claim :claim/value])))
    (is (= 1300.00M (get-in result [:proof-of-cash/bridge
                                    :claim-node/basis :basis/left
                                    :claim-node/claim :claim/value])))
    (is (some? (:proof-of-cash/bridge result)))))

(deftest proof-of-cash-fails-when-unexplained-bridge-difference-exists
  (let [result (poc/proof-of-cash
                {:id "poc-2026-11"
                 :scope period-scope
                 :book book-side
                 :bank bank-side
                 :reconciling-items []})
        report (:proof-of-cash/bridge-report result)
        failed-result (first (filter check/failed? (:check-report/results report)))
        finding (first (:check/findings failed-result))]
    (is (= :failed (:proof-of-cash/outcome result)))
    (is (= :failed (:check-report/outcome report)))
    (is (= 1200.00M (:finding/expected finding)))
    (is (= 1300.00M (:finding/actual finding)))
    (is (= 100.00M (:finding/difference finding)))))

(deftest proof-of-cash-fails-when-a-side-does-not-roll-forward
  (let [bad-book (assoc book-side :closing (node "book-closing" 1250.00M "book-closing"))
        result (poc/proof-of-cash
                {:id "poc-bad-book"
                 :scope period-scope
                 :book bad-book
                 :bank bank-side
                 :reconciling-items [(outstanding-check)]})]
    (is (= :failed (:proof-of-cash/outcome result)))
    (is (= :failed (:check-report/outcome
                    (:roll-forward/check-report (:proof-of-cash/book result)))))))

(deftest proof-of-cash-validates-scope-and-items
  (testing "item scope must match"
    (let [bad-item {:reconciling-item/type :outstanding-check
                    :reconciling-item/effect :add
                    :reconciling-item/claim
                    (claim/evidenced-node
                     (fx/make-claim "outstanding-check" 100.00M fx/scope)
                     [(fx/ev-ref "check-100")])}]
      (is (thrown? clojure.lang.ExceptionInfo
                   (poc/proof-of-cash
                    {:id "poc-bad-scope"
                     :scope period-scope
                     :book book-side
                     :bank bank-side
                     :reconciling-items [bad-item]})))))
  (testing "effect must be add or subtract"
    (let [bad-item (assoc (outstanding-check) :reconciling-item/effect :net)]
      (is (thrown? clojure.lang.ExceptionInfo
                   (poc/proof-of-cash
                    {:id "poc-bad-effect"
                     :scope period-scope
                     :book book-side
                     :bank bank-side
                     :reconciling-items [bad-item]})))))
  (testing "negative reconciling amount rejected"
    (let [bad-item {:reconciling-item/type :outstanding-check
                    :reconciling-item/effect :add
                    :reconciling-item/claim
                    (node "outstanding-check" -100.00M "check-neg")}]
      (is (thrown? clojure.lang.ExceptionInfo
                   (poc/proof-of-cash
                    {:id "poc-neg"
                     :scope period-scope
                     :book book-side
                     :bank bank-side
                     :reconciling-items [bad-item]}))))))
