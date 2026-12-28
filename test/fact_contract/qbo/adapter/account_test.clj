(ns fact-contract.qbo.adapter.account-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.qbo.adapter.account :as account]))

(defn- read-resource-edn [path]
  (let [resource (io/resource path)]
    (when-not resource
      (throw (ex-info "EDN resource not found" {:path path})))
    (with-open [rdr (io/reader resource)]
      (edn/read-string (slurp rdr)))))

(def raw-accounts
  (get-in (read-resource-edn "qbo/accounts-sample.edn") [:QueryResponse :Account]))

(deftest accounts-sample-loads
  (is (seq raw-accounts)))

(deftest account->domain
  (let [raw (first raw-accounts)
        domain-account (account/account->domain raw)]
    (is (= (str (:Id raw)) (:account-id domain-account)))
    (is (= (:Name raw) (:account-name domain-account)))
    (is (= (:AccountType raw) (:account-type domain-account)))
    (is (not (contains? domain-account :account-number)))))

(deftest account->domain-with-account-number
  (let [raw {:Id "43"
             :Name "Loan Payable"
             :AccountType "Liability"
             :AcctNum "2300"}
        domain-account (account/account->domain raw)]
    (is (= {:account-id "43"
            :account-name "Loan Payable"
            :account-type "Liability"
            :account-number "2300"}
           domain-account))))

(deftest account->domain-ignores-blank-account-number
  (let [raw {:Id "43"
             :Name "Loan Payable"
             :AccountType "Liability"
             :AcctNum "  "}
        domain-account (account/account->domain raw)]
    (is (not (contains? domain-account :account-number)))))

(deftest accounts->domain-indexed-by-ledger-account-key
  (let [accounts (account/accounts->domain raw-accounts "sandbox")
        first-id (str (:Id (first raw-accounts)))]
    (is (map? accounts))
    (is (every? (fn [[[_ tenant account-id] domain-account]]
                  (and (= "sandbox" tenant)
                       (= account-id (:account-id domain-account))))
                accounts))
    (is (contains? accounts [:quickbooks "sandbox" first-id]))))

(deftest accounts->domain-keeps-tenants-apart
  (let [raw (first raw-accounts)
        account-id (str (:Id raw))
        tenant-a (account/accounts->domain [raw] "tenant-a")
        tenant-b (account/accounts->domain [raw] "tenant-b")]
    (is (contains? tenant-a [:quickbooks "tenant-a" account-id]))
    (is (contains? tenant-b [:quickbooks "tenant-b" account-id]))
    (is (not (contains? tenant-a [:quickbooks "tenant-b" account-id])))))

(deftest accounts->domain-is-valid-domain-accounts
  (is (s/valid? :fact-contract.domain/accounts
                (account/accounts->domain raw-accounts "sandbox"))))

(deftest normal-balance-uses-qbo-classification
  (is (= :debit (account/normal-balance {:Classification "Asset"})))
  (is (= :debit (account/normal-balance {:Classification "Expense"})))
  (is (= :credit (account/normal-balance {:Classification "Liability"})))
  (is (= :credit (account/normal-balance {:Classification "Equity"})))
  (is (= :credit (account/normal-balance {:Classification "Revenue"})))
  (is (nil? (account/normal-balance {:Classification "Unknown"}))))

(deftest normal-balances-maps-account-ids
  (let [balances (account/normal-balances
                  [{:Id "1" :Classification "Asset"}
                   {:Id "2" :Classification "Liability"}
                   {:Id "3" :Classification "Unknown"}])]
    (is (= {"1" :debit "2" :credit} balances))))
