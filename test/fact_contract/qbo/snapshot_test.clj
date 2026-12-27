(ns fact-contract.qbo.snapshot-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.qbo.snapshot :as snap]))

(defn- read-resource-edn [path]
  (with-open [rdr (io/reader (io/resource path))]
    (edn/read-string (slurp rdr))))

(def fixture (read-resource-edn "qbo/evidence-snapshot-2026-11-30.edn"))

(deftest fixture-is-valid-snapshot
  (is (s/valid? ::snap/snapshot fixture))
  (is (= "qbo-sandbox-2026-11-30-v1" (:snapshot-id fixture)))
  (is (= :quickbooks (:accounting-system fixture)))
  (is (string? (:accounting-tenant fixture)))
  (is (string? (:captured-at fixture)))
  (is (= {:start-date "2026-11-01"
          :end-date "2026-11-30"
          :as-of "2026-11-30"}
         (:period fixture)))
  (is (= #{:accounts-query
           :trial-balance-params
           :general-ledger-params
           :balance-sheet-params}
         (set (keys (:requests fixture)))))
  (is (= #{:accounts :trial-balance :general-ledger :balance-sheet}
         (set (keys (:raw fixture)))))
  (is (seq (get-in fixture [:raw :accounts :QueryResponse :Account])))
  (is (seq (get-in fixture [:raw :trial-balance :Rows :Row])))
  (is (seq (get-in fixture [:raw :general-ledger :Rows :Row])))
  (is (seq (get-in fixture [:raw :balance-sheet :Rows :Row]))))

(deftest make-snapshot-assembles-shape
  (let [raw (:raw fixture)
        snapshot (snap/make-snapshot
                  {:snapshot-id "test-snapshot"
                   :accounting-tenant "sandbox"
                   :captured-at "2026-12-27T00:00:00Z"
                   :start-date "2026-11-01"
                   :end-date "2026-11-30"
                   :as-of "2026-11-30"
                   :trial-balance-params {"start_date" "2026-11-01"
                                          "end_date" "2026-11-30"}
                   :general-ledger-params {"start_date" "2026-11-01"
                                           "end_date" "2026-11-30"}
                   :balance-sheet-params {"start_date" "2026-11-01"
                                          "end_date" "2026-11-30"}
                   :raw raw})]
    (is (s/valid? ::snap/snapshot snapshot))
    (is (= :quickbooks (:accounting-system snapshot)))
    (is (= snap/default-accounts-query
           (get-in snapshot [:requests :accounts-query])))
    (is (= raw (:raw snapshot)))))
