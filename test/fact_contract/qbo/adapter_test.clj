(ns fact-contract.qbo.adapter-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing] :as t]
   [fact-contract.qbo.adapter :as adapter]
   [fact-contract.domain :as domain]))

(defn read-resource-edn [path]
  (let [resource (io/resource path)]
    (when-not resource
      (throw (ex-info "EDN resource not found" {:path path})))
    (with-open [rdr (io/reader resource)]
      (edn/read-string (slurp rdr)))))

(def accounts-sample (read-resource-edn "qbo/accounts-sample.edn"))
(def journal-entries-sample (read-resource-edn "qbo/journal-entries-sample.edn"))

(def raw-accounts
  (get-in accounts-sample [:QueryResponse :Account]))

(def raw-journal-entries
  (get-in journal-entries-sample [:QueryResponse :JournalEntry]))

(deftest samples-load
  (is (seq raw-accounts))
  (is (seq raw-journal-entries)))

(deftest account->domain
  (let [raw (first raw-accounts)
        account (adapter/account->domain raw)]
    (is (= (str (:Id raw)) (:account-id account)))
    (is (= (:Name raw) (:account-name account)))
    (is (= (:AccountType raw) (:account-type account)))
    (is (not (contains? account :account-number)))))

(deftest account->domain-with-account-number
  (let [raw {:Id "43"
             :Name "Loan Payable"
             :AccountType "Liability"
             :AcctNum "2300"}
        account (adapter/account->domain raw)]
    (is (= {:account-id "43"
            :account-name "Loan Payable"
            :account-type "Liability"
            :account-number "2300"}
           account))))

(deftest account->domain-ignores-blank-account-number
  (let [raw {:Id "43"
             :Name "Loan Payable"
             :AccountType "Liability"
             :AcctNum "  "}
        account (adapter/account->domain raw)]
    (is (not (contains? account :account-number)))))

(deftest accounts->domain-indexed-by-ledger-account-key
  (let [accounts (adapter/accounts->domain raw-accounts "sandbox")
        first-id (str (:Id (first raw-accounts)))]
    (is (map? accounts))
    (is (every? (fn [[[_ tenant account-id] account]]
                  (and (= "sandbox" tenant)
                       (= account-id (:account-id account))))
                accounts))
    (is (contains? accounts [:quickbooks "sandbox" first-id]))))

(deftest accounts->domain-keeps-tenants-apart
  (let [raw (first raw-accounts)
        account-id (str (:Id raw))
        tenant-a (adapter/accounts->domain [raw] "tenant-a")
        tenant-b (adapter/accounts->domain [raw] "tenant-b")]
    (is (contains? tenant-a [:quickbooks "tenant-a" account-id]))
    (is (contains? tenant-b [:quickbooks "tenant-b" account-id]))
    (is (not (contains? tenant-a [:quickbooks "tenant-b" account-id])))))

(deftest accounts->domain-is-valid-domain-accounts
  (is (s/valid? :fact-contract.domain/accounts
                (adapter/accounts->domain raw-accounts "sandbox"))))

(deftest journal-entry->domain
  (let [raw (first raw-journal-entries)
        entry (adapter/journal-entry->domain raw "sandbox")]
    (is (= {:accounting-system :quickbooks
            :accounting-tenant "sandbox"
            :accounting-record-type :manual-or-adjusting-journal-entry
            :accounting-record-id (str (:Id raw))}
           (:accounting-record-ref entry)))
    (is (= (:TxnDate raw) (:txn-date entry)))
    (is (= (count (:Line raw))
           (count (:entry-lines entry))))
    (is (every? #(contains? #{:debit :credit} (:posting-type %))
                (:entry-lines entry)))))

(deftest qbo-sample-passes-import-validation
  (let [raw (first raw-journal-entries)
        entry (adapter/journal-entry->domain raw "sandbox")
        result (domain/accept-entry entry)]
    (is (= true (:accepted? result)))
    (is (= entry (:entry result)))))

(deftest all-sample-journal-entries-pass-import-validation
  (doseq [raw raw-journal-entries]
    (let [entry (adapter/journal-entry->domain raw "sandbox")
          result (domain/accept-entry entry)]
      (is (= true (:accepted? result))))))
