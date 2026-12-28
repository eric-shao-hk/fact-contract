(ns fact-contract.qbo.adapter.journal-entry
  "Map QBO JournalEntry entities to normalized manual journal entries.

  QBO's JournalEntry entity represents manual or adjusting journal entries,
  not automatic postings such as invoices or payments."
  (:require
   [fact-contract.qbo.adapter :as adapter]
   [fact-contract.qbo.schema :as qbo-schema]))

(defn- line->domain [raw-line]
  (let [{:keys [Id Amount JournalEntryLineDetail]} raw-line
        {:keys [PostingType AccountRef]} JournalEntryLineDetail
        {:keys [value]} AccountRef]
    {:line-id (str Id)
     :account-id (str value)
     :posting-type (adapter/posting-type->domain PostingType)
     :amount (bigdec Amount)}))

(defn journal-entry->domain
  "Map one raw QBO JournalEntry map to our domain entry.
   accounting-tenant defaults to \"sandbox\" for sample data."
  ([raw-entry]
   (journal-entry->domain raw-entry "sandbox"))
  ([raw-entry accounting-tenant]
   (let [{:keys [Id TxnDate Line]} raw-entry]
     {:accounting-record-ref {:accounting-system qbo-schema/accounting-system
                              :accounting-tenant accounting-tenant
                              :accounting-record-type :manual-or-adjusting-journal-entry
                              :accounting-record-id (str Id)}
      :txn-date TxnDate
      :entry-lines (mapv line->domain Line)})))
