(ns fact-contract.qbo.schema
  "QuickBooks Online-specific vocabulary. The core domain stays vendor-agnostic."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain]))

(def source-system
  "The source-system keyword used for QuickBooks Online records."
  :quickbooks)

(s/def ::source-record-type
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

(defn- qbo-source? [source]
  (= source-system (:source-system source)))

(defn- qbo-source-record-type? [source]
  (s/valid? ::source-record-type (:source-record-type source)))

;; A QBO source must satisfy three things:
;;   1. valid core source shape (:fact-contract.domain/source)
;;   2. source-system is :quickbooks
;;   3. source-record-type is one of QBO's record types
(s/def ::source
  (s/and :fact-contract.domain/source
         qbo-source?
         qbo-source-record-type?))
