(ns fact-contract.core.review-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.core.review :as review]))

(defn- cash-node
  ([record-id]
   (cash-node record-id "2026-11-30"))
  ([record-id id]
   (claim/evidenced-node
    (fx/make-claim id 2901.00M)
    [(fx/ev-ref record-id)])))

(defn- make-review
  [node]
  (review/review
   {:id "review-1"
    :target-claim-id (get-in node [:claim-node/claim :claim/id])
    :target-claim-version (get-in node [:claim-node/claim :claim/version])
    :reviewer "advisor"
    :conclusion :no-exception
    :reviewed-evidence-hashes (drill/evidence-hashes node)
    :reviewed-at "2026-12-30T00:00:00Z"}))

(deftest review-shape
  (let [node (cash-node "cash-line")
        r (make-review node)]
    (is (s/valid? ::review/review r))
    (is (= :no-exception (:review/conclusion r)))
    (is (= #{"hash-cash-line"} (:review/reviewed-evidence-hashes r)))))

(deftest review-requires-complete-metadata
  (let [node (cash-node "cash-line")
        base {:id "review-1"
              :target-claim-id "cash-line"
              :target-claim-version "2026-11"
              :reviewer "advisor"
              :conclusion :no-exception
              :reviewed-evidence-hashes (drill/evidence-hashes node)
              :reviewed-at "2026-12-30T00:00:00Z"}]
    (testing "missing reviewer"
      (is (thrown? clojure.lang.ExceptionInfo
                   (review/review (dissoc base :reviewer)))))
    (testing "invalid conclusion"
      (is (thrown? clojure.lang.ExceptionInfo
                   (review/review (assoc base :conclusion :unknown)))))
    (testing "missing evidence hashes is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (review/review (dissoc base :reviewed-evidence-hashes)))))
    (testing "empty evidence hash set is valid"
      (is (s/valid? ::review/review
                    (review/review (assoc base :reviewed-evidence-hashes #{})))))))

(deftest review-status-is-current-when-nothing-changed
  (let [node (cash-node "cash-line")]
    (is (= :current (review/review-status (make-review node) node)))))

(deftest review-status-is-stale-when-claim-version-changes
  (let [node (cash-node "cash-line")
        r (make-review node)
        newer (update-in node [:claim-node/claim :claim/version] (constantly "2026-12"))]
    (is (= :stale (review/review-status r newer)))))

(deftest review-status-is-stale-when-evidence-hash-changes
  (let [node (cash-node "cash-line")
        r (make-review node)
        changed (cash-node "cash-line-v2")]
    (is (= :stale (review/review-status r changed)))))

(deftest review-status-detects-target-mismatch
  (let [node (cash-node "cash-line")
        r (make-review node)
        other (cash-node "cash-line" "petty-cash")]
    (is (= :target-mismatch (review/review-status r other)))))

(deftest review-status-rejects-invalid-inputs
  (let [node (cash-node "cash-line")]
    (is (thrown? clojure.lang.ExceptionInfo
                 (review/review-status {:review/id "bad"} node)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (review/review-status (make-review node) {})))))

(deftest evidence-hashes-collects-composed-and-compared-refs
  (let [a (cash-node "cash-line")
        b (claim/evidenced-node (fx/make-claim "savings" 800.00M)
                                [(fx/ev-ref "savings-line")])
        composed (claim/composed-node (fx/make-claim "cash" 2901.00M)
                                      fx/rule
                                      [a b])]
    (is (= #{"hash-cash-line" "hash-savings-line"}
           (drill/evidence-hashes composed)))))
