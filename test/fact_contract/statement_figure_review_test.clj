(ns fact-contract.statement-figure-review-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.statement-figure-review :as review]))

(def figure-key
  [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"])

(def other-figure-key
  [:quickbooks "sandbox" :balance-sheet "Cash" "2025-12-31"])

(def valid-review
  {:statement-figure-key figure-key
   :reviewed-by "reviewer"
   :review-conclusion :no-exception
   :reviewed-evidence-version "snapshot-2025-12-31-v1"})

(deftest review-status-vocabulary
  (doseq [status [:unreviewed :current :stale :invalid-review :scope-mismatch]]
    (is (s/valid? ::review/review-status status)))
  (is (not (s/valid? ::review/review-status :pass))))

(deftest unreviewed-when-no-review
  (is (= :unreviewed
         (review/review-status figure-key nil "v1"))))

(deftest current-when-review-matches-scope-and-evidence-version
  (doseq [conclusion [:no-exception :exception :open-item]]
    (testing conclusion
      (is (= :current
             (review/review-status
              figure-key
              (assoc valid-review :review-conclusion conclusion)
              "snapshot-2025-12-31-v1"))))))

(deftest stale-when-evidence-version-differs
  (is (= :stale
         (review/review-status figure-key valid-review "snapshot-2025-12-31-v2"))))

(deftest scope-mismatch-when-review-is-for-another-figure
  (is (= :scope-mismatch
         (review/review-status other-figure-key valid-review
                               "snapshot-2025-12-31-v1"))))

(deftest invalid-review-when-metadata-is-malformed
  (is (= :invalid-review
         (review/review-status figure-key
                               (dissoc valid-review :reviewed-by)
                               "snapshot-2025-12-31-v1")))
  (is (= :invalid-review
         (review/review-status figure-key
                               (assoc valid-review :review-conclusion :ok)
                               "snapshot-2025-12-31-v1"))))
