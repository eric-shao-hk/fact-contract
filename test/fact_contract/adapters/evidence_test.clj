(ns fact-contract.adapters.evidence-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.evidence :as evidence]
   [fact-contract.core.claim :as claim]))

(deftest canonical-string-and-content-hash-are-deterministic
  (let [a {:b 2 :a 1 :nested {:y "two" :x "one"}}
        b (into {} (reverse (seq a)))
        h (evidence/content-hash a)]
    (is (= (evidence/canonical-string a)
           (evidence/canonical-string b)))
    (is (= h (evidence/content-hash b)))
    (is (= 64 (count h)))
    (is (not= h (evidence/content-hash (assoc a :a 9))))
    (is (= (evidence/content-hash #{2 1})
           (evidence/content-hash #{1 2})))))

(deftest evidence-ref-builds-valid-core-reference
  (let [snapshot {:snapshot-id "snap-1"
                  :captured-at "2026-12-30T00:00:00Z"}
        record {:account-id "35" :debit "1200.00" :credit "0.00"}
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :trial-balance-row
              :record-id "35"
              :record record
              :locator {:account-id "35"}})]
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :ledger (:evidence/source ref)))
    (is (= :internal (:evidence/source-tier ref)))
    (is (= :trial-balance-row (:evidence/record-type ref)))
    (is (= "35" (:evidence/record-id ref)))
    (is (= "2026-12-30T00:00:00Z" (:evidence/captured-at ref)))
    (is (= (evidence/content-hash record) (:evidence/content-hash ref)))
    (is (= {:account-id "35" :snapshot-id "snap-1"} (:evidence/locator ref)))))

(deftest evidence-ref-requires-snapshot-captured-at
  (is (thrown? clojure.lang.ExceptionInfo
               (evidence/evidence-ref
                {:snapshot {}
                 :source :ledger
                 :source-tier :internal
                 :record-type :trial-balance-row
                 :record-id "35"
                 :record {:account-id "35"}}))))
