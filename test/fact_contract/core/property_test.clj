(ns fact-contract.core.property-test
  (:require
   [clojure.test.check.clojure-test :refer [defspec]]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]
   [fact-contract.core.evidence :as evidence]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.core.review :as review]
   [fact-contract.core.scope :as scope]))

(def gen-entity
  (gen/fmap #(str "entity-" %) (gen/choose 0 20)))

(def gen-date
  (gen/elements ["2026-10-31" "2026-11-30" "2026-12-31"]))

(def gen-currency
  (gen/elements [nil :USD :EUR :HKD]))

(def gen-figure
  (gen/elements ["Cash" "Checking" "Savings"]))

(def gen-scope
  (gen/fmap
   (fn [[entity figure as-of currency]]
     (scope/scope
      (cond-> {:scope/entity entity
               :scope/figure figure
               :scope/as-of as-of}
        currency (assoc :scope/currency currency))))
   (gen/tuple gen-entity gen-figure gen-date gen-currency)))

(defspec scope-compatibility-is-reflexive-symmetric-and-mismatch-based 100
  (prop/for-all [a gen-scope
                 b gen-scope]
    (and (scope/compatible? a a)
         (= (scope/compatible? a b)
            (scope/compatible? b a))
         (= (scope/compatible? a b)
            (empty? (scope/mismatches a b))))))

(defspec review-status-tracks-claim-and-evidence-versions 50
  (prop/for-all [value (gen/choose 0 10000)
                 record-id (gen/fmap #(str "row-" %) (gen/choose 0 100))]
    (let [node (claim/evidenced-node
                (fx/make-claim "cash" (bigdec value))
                [(fx/ev-ref record-id)])
          r (review/review
             {:id "review-1"
              :target-claim-id "cash"
              :target-claim-version "2026-11"
              :reviewer "advisor"
              :conclusion :no-exception
              :reviewed-evidence-hashes (drill/evidence-hashes node)
              :reviewed-at "2026-12-30T00:00:00Z"})
          newer (update-in node [:claim-node/claim :claim/version]
                           (constantly "2026-12"))
          changed-evidence (claim/evidenced-node
                            (fx/make-claim "cash" (bigdec value))
                            [(fx/ev-ref (str record-id "-v2"))])]
      (and (= :current (review/review-status r node))
           (= :stale (review/review-status r newer))
           (= :stale (review/review-status r changed-evidence))))))

(defspec composition-sum-check-and-failed-diagnostics 50
  (prop/for-all [a (gen/choose -1000 1000)
                 b (gen/choose -1000 1000)]
    (let [x (bigdec a)
          y (bigdec b)
          total (+ x y)
          children [(claim/evidenced-node (fx/make-claim "a" x) [(fx/ev-ref "a-gl")])
                    (claim/evidenced-node (fx/make-claim "b" y) [(fx/ev-ref "b-gl")])]
          passing (claim/composed-node (fx/make-claim "total" total)
                                       fx/rule
                                       children)
          failing (claim/composed-node (fx/make-claim "total" (+ total 1M))
                                       fx/rule
                                       children)
          failed-result (check/check failing)
          finding (first (:check/findings failed-result))]
      (and (check/passed? (check/check passing))
           (check/failed? failed-result)
           (== total (:finding/expected finding))
           (== (+ total 1M) (:finding/actual finding))
           (== 1M (:finding/difference finding))))))

(defspec evidence-sufficiency-respects-source-tier-and-min-count 50
  (prop/for-all [value (gen/choose 0 10000)
                 tier (gen/elements [:internal :external :independent])]
    (let [policy (evidence/policy
                  {:id :dd/test
                   :version "policy-v1"
                   :requirements
                   {:existence (evidence/requirement
                                {:assertion :existence
                                 :allowed-tiers #{:external :independent}
                                 :min-count 1})}})
          node (claim/evidenced-node
                (fx/make-claim "cash-exists" (bigdec value) fx/scope :existence)
                [(fx/ev-ref "source" "row-1" tier)])
          result (evidence/check-sufficiency policy node)]
      (if (= tier :internal)
        (evidence/insufficient? result)
        (evidence/sufficient? result)))))
