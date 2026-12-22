(ns fact-contract.domain-test
  (:require [fact-contract.domain :as sut]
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
