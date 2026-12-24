(ns fact-contract.domain-test
  (:require [clojure.spec.alpha :as s]
            [fact-contract.domain :as sut]
            [clojure.test :refer [deftest is testing] :as t]))

;; (def accounts
;;   {"4010" {:account-id "4010"
;;            :account-name "Product sales - EU"
;;            :account-type "Income"}
;;    "1200" {:account-id "1200"
;;            :account-name "Cash"
;;            :account-type "Bank"}})

(def raw-entry
  {:source {:source-system :quickbooks
            :source-tenant "sandbox"
            :source-record-type :journal-entry
            :source-record-id "16536"}
   :txn-date "2025-03-22"
   :entry-lines [{:line-id "1"
                  :account-id "4010"
                  :posting-type :debit
                  :amount 240096.36M}
                 {:line-id "2"
                  :account-id "1200"
                  :posting-type :credit
                  :amount 240096.36M}]})

(deftest accepts-balanced-entry
  (is (= {:accepted? true :entry raw-entry}
         (sut/accept-entry raw-entry)))
  (is (true? (sut/acceptable-entry? raw-entry))))

(deftest rejects-import-reasons
  (testing "invalid shape"
    (is (= {:accepted? false :reasons [:invalid-shape]}
           (sut/accept-entry (dissoc raw-entry :source))))
    (is (= {:accepted? false :reasons [:invalid-shape]}
           (sut/accept-entry
            (update raw-entry :source dissoc :source-record-type))))
    (is (= {:accepted? false :reasons [:invalid-shape]}
           (sut/accept-entry (dissoc raw-entry :txn-date)))))
  (testing "too few lines"
    (is (= {:accepted? false :reasons [:too-few-lines]}
           (sut/accept-entry
            (assoc raw-entry :entry-lines
                   [(first (:entry-lines raw-entry))])))))
  (testing "duplicate line-id"
    (is (= {:accepted? false :reasons [:duplicate-line-id]}
           (sut/accept-entry
            (update raw-entry :entry-lines
                    conj (first (:entry-lines raw-entry)))))))
  (testing "unbalanced"
    (is (= {:accepted? false :reasons [:unbalanced]}
           (sut/accept-entry
            (assoc-in raw-entry [:entry-lines 0 :amount] 1M))))))

(deftest fsli-definitions-shape
  (let [definitions {"Revenue" {:fsli "Revenue"
                                :classification :revenue
                                :normal-balance :credit
                                :presentation-sign :positive}
                     "Cost of sales" {:fsli "Cost of sales"
                                      :classification :expense
                                      :normal-balance :debit
                                      :presentation-sign :negative}}]
    (is (s/valid? :fact-contract.domain/fsli-definitions definitions))
    (is (not (s/valid? :fact-contract.domain/fsli-definitions
                       {"Revenue" (assoc (get definitions "Revenue")
                                         :fsli "Cost of sales")})))
    (is (not (s/valid? :fact-contract.domain/fsli-definition
                       (dissoc (get definitions "Revenue")
                               :classification))))))

(deftest accounts-shape
  (let [key [:quickbooks "sandbox" "43"]
        account {:account-id "43"
                 :account-name "Loan Payable"
                 :account-type "Liability"}]
    (is (s/valid? :fact-contract.domain/accounts {key account}))
    (is (not (s/valid? :fact-contract.domain/accounts
                       {[:quickbooks "sandbox" "99"] account})))
    (is (not (s/valid? :fact-contract.domain/accounts
                       {[:quickbooks "sandbox"] account})))))

(deftest source-system-is-open
  (is (s/valid? :fact-contract.domain/source
                {:source-system :xero
                 :source-tenant "org-123"
                 :source-record-type :some-record
                 :source-record-id "abc"})))

(deftest statement-figure-shape
  (let [figure {:source-system :quickbooks
                :source-tenant "sandbox"
                :statement-type :balance-sheet
                :fsli "Trade receivables"
                :as-of "2025-12-31"
                :value 3310000M}]
    (is (s/valid? :fact-contract.domain/statement-figure figure))
    (is (= [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"]
           (sut/statement-figure-key figure)))
    (is (s/valid? :fact-contract.domain/statement-figure-key
                  (sut/statement-figure-key figure)))
    (is (not (s/valid? :fact-contract.domain/statement-figure
                       (assoc figure :statement-type :profit-and-loss))))
    (is (not (s/valid? :fact-contract.domain/statement-figure
                       (assoc figure :as-of "2025-02-30"))))
    (is (not (s/valid? :fact-contract.domain/statement-figure
                       (dissoc figure :value))))
    (is (not (s/valid? :fact-contract.domain/statement-figure
                       (assoc figure :fsli ""))))))


