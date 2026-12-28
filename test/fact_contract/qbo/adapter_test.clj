(ns fact-contract.qbo.adapter-test
  (:require
   [clojure.test :refer [deftest is]]
   [fact-contract.qbo.adapter :as adapter]))

(deftest parse-money-handles-blank-valid-and-invalid-cells
  (is (= 0M (adapter/parse-money nil)))
  (is (= 0M (adapter/parse-money "")))
  (is (= 52.30M (adapter/parse-money "52.30")))
  (is (nil? (adapter/parse-money "not-a-number"))))

(deftest posting-type->domain-maps-debit-and-credit
  (is (= :debit (adapter/posting-type->domain "Debit")))
  (is (= :credit (adapter/posting-type->domain "Credit")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown QBO PostingType"
                        (adapter/posting-type->domain "Other"))))
