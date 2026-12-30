(ns fact-contract.core.finding-review-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.core.fixtures :as fx]))

(def finding
  fx/finding)

(defn- make-review
  [f]
  (finding-review/finding-review
   {:id "finding-review-1"
    :finding-id (:finding/id f)
    :reviewer "advisor"
    :management-response "Revenue was reversed due to a return."
    :conclusion :exception
    :reviewed-evidence-hashes (finding-review/evidence-hashes f)
    :reviewed-at "2026-12-30T00:00:00Z"}))

(deftest finding-review-shape-and-current-status
  (let [review (make-review finding)]
    (is (s/valid? ::finding-review/finding-review review))
    (is (= :exception (:finding-review/conclusion review)))
    (is (= #{"hash-gl-1"} (:finding-review/reviewed-evidence-hashes review)))
    (is (= :current (finding-review/review-status review finding)))))

(deftest finding-review-becomes-stale-when-evidence-changes
  (let [review (make-review finding)
        changed (assoc-in finding [:finding/evidence-refs 0 :evidence/content-hash]
                          "hash-changed")]
    (is (= :stale (finding-review/review-status review changed)))))

(deftest finding-review-detects-target-mismatch
  (let [review (make-review finding)
        other (assoc finding :finding/id "another-finding")]
    (is (= :target-mismatch (finding-review/review-status review other)))))

(deftest effective-status-maps-current-review-conclusions
  (let [open-finding finding]
    (doseq [[conclusion response expected]
            [[:no-exception "" :dismissed]
             [:exception "Management confirmed the return." :confirmed]
             [:open-item "" :open]
             [:open-item "We are checking support." :answered]]]
      (let [review (finding-review/finding-review
                    {:id (str "review-" (name conclusion) "-" (hash response))
                     :finding-id (:finding/id open-finding)
                     :reviewer "advisor"
                     :management-response response
                     :conclusion conclusion
                     :reviewed-evidence-hashes (finding-review/evidence-hashes open-finding)
                     :reviewed-at "2026-12-30T00:00:00Z"})]
        (is (= expected
               (finding-review/effective-status open-finding review)))))))

(deftest effective-status-ignores-missing-stale-or-mismatched-review
  (let [review (make-review finding)
        stale (assoc-in finding [:finding/evidence-refs 0 :evidence/content-hash]
                        "changed")
        other (assoc finding :finding/id "other")]
    (is (= :open (finding-review/effective-status finding nil)))
    (is (= :open (finding-review/effective-status stale review)))
    (is (= :open (finding-review/effective-status other review)))))

(deftest finding-review-validates-shape-and-optional-response
  (let [review (make-review finding)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (finding-review/finding-review
                  {:id "bad"
                   :finding-id "f"
                   :reviewer "advisor"
                   :conclusion :invalid
                   :reviewed-evidence-hashes #{"h"}
                   :reviewed-at "2026-12-30T00:00:00Z"})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (finding-review/review-status {:finding-review/id "bad"} finding)))
    (let [without-response (finding-review/finding-review
                            {:id "finding-review-2"
                             :finding-id (:finding/id finding)
                             :reviewer "advisor"
                             :conclusion :open-item
                             :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
                             :reviewed-at "2026-12-30T00:00:00Z"})]
      (is (= "" (:finding-review/management-response without-response)))
      (is (= [] (:finding-review/response-evidence-refs without-response))))))

(deftest response-evidence-makes-open-item-answered
  (let [evidence-ref (first (:finding/evidence-refs finding))
        review (finding-review/finding-review
                {:id "finding-review-evidence"
                 :finding-id (:finding/id finding)
                 :reviewer "advisor"
                 :conclusion :open-item
                 :response-evidence-refs [evidence-ref]
                 :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
                 :reviewed-at "2026-12-30T00:00:00Z"})]
    (is (s/valid? ::finding-review/finding-review review))
    (is (= [evidence-ref] (:finding-review/response-evidence-refs review)))
    (is (= :answered (finding-review/effective-status finding review)))))
