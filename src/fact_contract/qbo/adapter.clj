(ns fact-contract.qbo.adapter
  "Shared helpers for QBO raw -> domain adapters.

  View-specific adapters live under fact-contract.qbo.adapter.*. This
  namespace only provides common value conversion used by them."
  (:require
   [clojure.string :as string]))

(defn blank-value?
  "True when a QBO scalar cell is nil or whitespace-only."
  [value]
  (or (nil? value)
      (string/blank? (str value))))

(defn parse-money
  "Parse a QBO money cell. Blank cells are zero; unparseable values are nil."
  [value]
  (if (blank-value? value)
    0M
    (try
      (bigdec (string/trim (str value)))
      (catch NumberFormatException _
        nil))))

(defn posting-type->domain
  "Map a QBO PostingType string to our debit/credit keyword."
  [posting-type]
  (case posting-type
    "Debit" :debit
    "Credit" :credit
    (throw (ex-info "Unknown QBO PostingType"
                    {:posting-type posting-type}))))
