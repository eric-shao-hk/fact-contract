(ns fact-contract.adapters.qbo-journal-entry-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]))

(defn- fixture
  []
  (-> (io/resource "fixtures/qbo-journal-entries.edn")
      slurp
      edn/read-string))

(defn- raw-entry
  [snapshot id]
  (->> (:journal-entries snapshot)
       (filter #(= id (:Id %)))
       first))

(deftest normalize-journal-entry-builds-plain-record
  (let [snapshot (fixture)
        raw (raw-entry snapshot "9001")
        entry (qbo/normalize-journal-entry {:snapshot snapshot :row raw})
        ref (:journal-entry/evidence-ref entry)]
    (is (= "9001" (:journal-entry/id entry)))
    (is (= "2026-11-28" (:journal-entry/txn-date entry)))
    (is (= "Period-end inventory adjustment" (:journal-entry/memo entry)))
    (is (= 2 (count (:journal-entry/lines entry))))
    (is (= 5000.00M (:journal-entry/total-debit entry)))
    (is (= 5000.00M (:journal-entry/total-credit entry)))
    (is (true? (:journal-entry/balanced? entry)))
    (is (= {:line/account-id "81"
            :line/account-name "Inventory"
            :line/posting-type :debit
            :line/amount 5000.00M
            :line/description "Inventory adjustment"}
           (first (:journal-entry/lines entry))))
    (is (s/valid? ::claim/evidence-ref ref))
    (is (= :ledger (:evidence/source ref)))
    (is (= :internal (:evidence/source-tier ref)))
    (is (= :qbo-journal-entry (:evidence/record-type ref)))
    (is (= "9001" (:evidence/record-id ref)))
    (is (= "2026-12-30T00:00:00Z" (:evidence/captured-at ref)))
    (is (= {:journal-entry-id "9001"
            :snapshot-id "qbo-je-snapshot-2026-11-30"}
           (:evidence/locator ref)))))

(deftest normalize-journal-entry-rejects-malformed-rows
  (let [snapshot (fixture)
        raw (raw-entry snapshot "9001")
        first-line (first (:Line raw))]
    (testing "missing Id"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot :row (dissoc raw :Id)}))))
    (testing "missing TxnDate"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot :row (dissoc raw :TxnDate)}))))
    (testing "empty Line"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot :row (assoc raw :Line [])}))))
    (testing "malformed amount"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot
                     :row (assoc raw :Line [(assoc first-line :Amount "bad")])}))))
    (testing "unknown posting type"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot
                     :row (assoc raw :Line
                                 [(assoc-in first-line
                                            [:JournalEntryLineDetail :PostingType]
                                            "Other")])}))))
    (testing "missing account ref"
      (is (thrown? clojure.lang.ExceptionInfo
                   (qbo/normalize-journal-entry
                    {:snapshot snapshot
                     :row (assoc raw :Line
                                 [(update first-line :JournalEntryLineDetail
                                          dissoc :AccountRef)])}))))))
