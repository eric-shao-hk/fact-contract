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
  {:accounting-record-ref {:accounting-system :quickbooks
            :accounting-tenant "sandbox"
            :accounting-record-type :manual-or-adjusting-journal-entry
            :accounting-record-id "16536"}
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
           (sut/accept-entry (dissoc raw-entry :accounting-record-ref))))
    (is (= {:accepted? false :reasons [:invalid-shape]}
           (sut/accept-entry
            (update raw-entry :accounting-record-ref dissoc :accounting-record-type))))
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

(deftest accounting-system-is-open
  (is (s/valid? :fact-contract.domain/accounting-record-ref
                {:accounting-system :xero
                 :accounting-tenant "org-123"
                 :accounting-record-type :some-record
                 :accounting-record-id "abc"})))

(deftest claim-owner-vocabulary
  (doseq [owner [:management :fact-contract-system :advisor]]
    (is (s/valid? :fact-contract.domain/claim-owner owner)))
  (is (not (s/valid? :fact-contract.domain/claim-owner :system))))

(deftest claim-metadata-shape
  (let [scope [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"]
        claim {:claim-owner :management
               :claim-scope scope
               :claim-provenance :tb-mapping
               :claim-version "2025-12-31"}]
    (is (s/valid? :fact-contract.domain/claim-metadata claim))
    (is (s/valid? :fact-contract.domain/claims {:expected-account-population claim}))
    (is (not (s/valid? :fact-contract.domain/claim-metadata
                       (assoc claim :claim-owner :system))))
    (is (not (s/valid? :fact-contract.domain/claim-metadata
                       (dissoc claim :claim-provenance))))
    (is (not (s/valid? :fact-contract.domain/claim-metadata
                       (assoc claim :claim-scope [:quickbooks "sandbox"]))))
    (is (not (s/valid? :fact-contract.domain/claim-metadata
                       (assoc claim :claim-version ""))))
    (is (not (s/valid? :fact-contract.domain/claims
                       {:unknown-subject claim})))
    (is (not (s/valid? :fact-contract.domain/claim-subject
                       :unknown-subject)))))

(deftest statement-figure-review-shape
  (let [review {:statement-figure-key
                [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"]
                :reviewed-by "reviewer"
                :review-conclusion :no-exception
                :reviewed-evidence-version "snapshot-2025-12-31-v1"}]
    (is (s/valid? :fact-contract.domain/statement-figure-review review))
    (doseq [conclusion [:no-exception :exception :open-item]]
      (is (s/valid? :fact-contract.domain/statement-figure-review
                    (assoc review :review-conclusion conclusion))))
    (is (not (s/valid? :fact-contract.domain/statement-figure-review
                       (assoc review :review-conclusion :ok))))
    (is (not (s/valid? :fact-contract.domain/statement-figure-review
                       (dissoc review :reviewed-evidence-version))))
    (is (not (s/valid? :fact-contract.domain/statement-figure-review
                       (assoc review :reviewed-evidence-version ""))))
    (is (not (s/valid? :fact-contract.domain/statement-figure-review
                       (assoc review :reviewed-by ""))))
    (is (not (s/valid? :fact-contract.domain/statement-figure-review
                       (assoc review :statement-figure-key [:quickbooks "sandbox"]))))))

(deftest statement-figure-shape
  (let [figure {:accounting-system :quickbooks
                :accounting-tenant "sandbox"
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


