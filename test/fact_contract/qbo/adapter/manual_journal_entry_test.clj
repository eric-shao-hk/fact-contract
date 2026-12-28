(ns fact-contract.qbo.adapter.manual-journal-entry-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter.manual-journal-entry :as manual-je]))

(defn- read-resource-edn [path]
  (let [resource (io/resource path)]
    (when-not resource
      (throw (ex-info "EDN resource not found" {:path path})))
    (with-open [rdr (io/reader resource)]
      (edn/read-string (slurp rdr)))))

(def raw-journal-entries
  (get-in (read-resource-edn "qbo/journal-entries-sample.edn")
          [:QueryResponse :JournalEntry]))

(deftest journal-entries-sample-loads
  (is (seq raw-journal-entries)))

(deftest raw->entry
  (let [raw (first raw-journal-entries)
        entry (manual-je/raw->entry raw "sandbox")]
    (is (= {:accounting-system :quickbooks
            :accounting-tenant "sandbox"
            :accounting-record-type :manual-journal-entry
            :accounting-record-id (str (:Id raw))}
           (:accounting-record-ref entry)))
    (is (= (:TxnDate raw) (:txn-date entry)))
    (is (= (count (:Line raw))
           (count (:entry-lines entry))))
    (is (every? #(contains? #{:debit :credit} (:posting-type %))
                (:entry-lines entry)))))

(deftest qbo-sample-passes-import-validation
  (let [raw (first raw-journal-entries)
        entry (manual-je/raw->entry raw "sandbox")
        result (domain/accept-entry entry)]
    (is (= true (:accepted? result)))
    (is (= entry (:entry result)))))

(deftest all-sample-journal-entries-pass-import-validation
  (doseq [raw raw-journal-entries]
    (let [entry (manual-je/raw->entry raw "sandbox")
          result (domain/accept-entry entry)]
      (is (= true (:accepted? result))))))
