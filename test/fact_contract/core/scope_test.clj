(ns fact-contract.core.scope-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.scope :as scope]))

(def as-of-scope
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Cash"
   :scope/as-of "2026-11-30"})

(def period-scope
  {:scope/entity "sandbox"
   :scope/statement :income-statement
   :scope/figure "Revenue"
   :scope/from "2026-11-01"
   :scope/to "2026-11-30"})

(deftest scope-shapes
  (is (scope/scope as-of-scope))
  (is (scope/scope period-scope))
  (testing "entity is required"
    (is (thrown? clojure.lang.ExceptionInfo
                 (scope/scope (dissoc as-of-scope :scope/entity)))))
  (testing "as-of and from/to cannot be mixed"
    (is (thrown? clojure.lang.ExceptionInfo
                 (scope/scope (assoc as-of-scope
                                     :scope/from "2026-11-01"
                                     :scope/to "2026-11-30")))))
  (testing "from and to must appear together"
    (is (thrown? clojure.lang.ExceptionInfo
                 (scope/scope (dissoc period-scope :scope/to)))))
  (testing "unknown scope keys are rejected"
    (is (thrown? clojure.lang.ExceptionInfo
                 (scope/scope (assoc as-of-scope :scope/unknown "x"))))))

(deftest scope-compatibility-ignores-figure
  (is (scope/compatible? as-of-scope
                         (assoc as-of-scope :scope/figure "Checking")))
  (is (scope/compatible? period-scope
                         (assoc period-scope :scope/figure "Cost of sales"))))

(deftest scope-compatibility-rejects-identity-mismatches
  (let [other-entity (assoc as-of-scope :scope/entity "other")
        other-date (assoc as-of-scope :scope/as-of "2026-10-31")
        usd (assoc as-of-scope :scope/currency :USD)
        eur (assoc as-of-scope :scope/currency :EUR)]
    (is (not (scope/compatible? as-of-scope other-entity)))
    (is (not (scope/compatible? as-of-scope other-date)))
    (is (not (scope/compatible? as-of-scope usd)))
    (is (not (scope/compatible? usd eur)))
    (is (= [:scope/as-of] (scope/mismatches as-of-scope other-date)))
    (is (= [:scope/currency] (scope/mismatches usd eur)))))
