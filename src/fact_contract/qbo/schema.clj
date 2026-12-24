(ns fact-contract.qbo.schema
  "QuickBooks Online-specific vocabulary. The core domain stays vendor-agnostic."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain]))

(def accounting-system
  "The accounting-system keyword used for QuickBooks Online records."
  :quickbooks)

(s/def ::accounting-record-type
  #{:invoice
    :payment
    :bill
    :bill-payment
    :credit-memo
    :deposit
    :inventory-adjustment
    :journal-entry
    :purchase
    :refund-receipt
    :sales-receipt})

(defn- qbo-accounting-system? [accounting-record]
  (= accounting-system (:accounting-system accounting-record)))

(defn- qbo-accounting-record-type? [accounting-record]
  (s/valid? ::accounting-record-type
            (:accounting-record-type accounting-record)))

;; A QBO accounting record must satisfy three things:
;;   1. valid core accounting-record shape (:fact-contract.domain/accounting-record)
;;   2. accounting-system is :quickbooks
;;   3. accounting-record-type is one of QBO's record types
(s/def ::accounting-record
  (s/and :fact-contract.domain/accounting-record
         qbo-accounting-system?
         qbo-accounting-record-type?))
