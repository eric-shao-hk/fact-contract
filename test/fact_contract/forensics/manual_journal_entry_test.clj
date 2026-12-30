(ns fact-contract.forensics.manual-journal-entry-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]
   [fact-contract.forensics.manual-journal-entry :as manual-je]))

(defn- fixture []
  (-> (io/resource "fixtures/qbo-journal-entries.edn")
      slurp
      edn/read-string))

(defn- normalized-entries []
  (let [snapshot (fixture)]
    (mapv #(qbo/normalize-journal-entry {:snapshot snapshot :row %})
          (:journal-entries snapshot))))

(deftest period-end-round-manual-je-produces-finding
  (let [entries (normalized-entries)
        findings (manual-je/period-end-findings
                  entries
                  {:period-end "2026-11-30"
                   :window-days 3
                   :round-unit 1000M})
        f (first findings)]
    (is (= 1 (count findings)))
    (is (s/valid? ::claim/finding f))
    (is (= "9001|:forensics/period-end-manual-je|pattern-v1" (:finding/id f)))
    (is (= :period-end-round-manual-je (:finding/type f)))
    (is (= :open (:finding/status f)))
    (is (= :forensics/period-end-manual-je (get-in f [:finding/rule :rule/id])))
    (is (= "pattern-v1" (get-in f [:finding/rule :rule/version])))
    (is (= {:period-end "2026-11-30"
            :window-days 3
            :round-unit 1000M
            :min-amount 0M}
           (get-in f [:finding/rule :rule/params])))
    (is (re-find #"9001" (:finding/message f)))
    (is (re-find #"5000" (:finding/message f)))
    (is (re-find #"2 day" (:finding/question f)))
    (is (= ["9001"]
           (mapv :evidence/record-id (:finding/evidence-refs f))))))

(deftest normal-entry-is-not-flagged
  (let [entries (normalized-entries)
        normal-entry (first (filter #(= "9002" (:journal-entry/id %)) entries))]
    (is (empty? (manual-je/period-end-findings
                 [normal-entry]
                 {:period-end "2026-11-30"
                  :window-days 3
                  :round-unit 1000M})))))

(deftest window-and-threshold-filter-pattern
  (let [entries (normalized-entries)]
    (testing "one-day window excludes entry two days before period end"
      (is (empty? (manual-je/period-end-findings
                   entries
                   {:period-end "2026-11-30"
                    :window-days 1
                    :round-unit 1000M}))))
    (testing "min amount excludes entry below threshold"
      (is (empty? (manual-je/period-end-findings
                   entries
                   {:period-end "2026-11-30"
                    :window-days 3
                    :round-unit 1000M
                    :min-amount 10000M}))))
    (testing "entry after period end is excluded"
      (let [entries' (mapv #(if (= "9001" (:journal-entry/id %))
                              (assoc % :journal-entry/txn-date "2026-12-01")
                              %)
                           entries)]
        (is (empty? (manual-je/period-end-findings
                     entries'
                     {:period-end "2026-11-30"
                      :window-days 3
                      :round-unit 1000M})))))))

(deftest pattern-validates-options-and-entries
  (let [entries (normalized-entries)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (manual-je/period-end-findings entries {})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (manual-je/period-end-findings
                  entries
                  {:period-end "2026-11-30" :window-days -1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (manual-je/period-end-findings
                  entries
                  {:period-end "2026-11-30" :round-unit 0})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (manual-je/period-end-findings
                  [(dissoc (first entries) :journal-entry/evidence-ref)]
                  {:period-end "2026-11-30"})))))
