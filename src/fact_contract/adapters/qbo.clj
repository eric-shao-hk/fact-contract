(ns fact-contract.adapters.qbo
  "Pure transformations from raw QBO-shaped snapshot data into core claims.

  This namespace performs no HTTP, token handling, or configuration. It turns
  a raw TrialBalance row into an evidenced account-balance ClaimNode with a
  stable evidence reference. Debit-positive balance is debit - credit."
  (:require
   [clojure.string :as str]
   [fact-contract.adapters.evidence :as evidence]
   [fact-contract.core.claim :as claim]))


(def default-claim-version "qbo-trial-balance-v1")

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- parse-amount
  [value field row]
  (cond
    (number? value) (bigdec value)
    (and (string? value) (not (str/blank? value)))
    (try
      (bigdec (str/trim value))
      (catch NumberFormatException _
        (invalid! (str "Invalid QBO TrialBalance " field)
                  {:field field :value value :row row})))
    :else
    (invalid! (str "Missing QBO TrialBalance " field)
              {:field field :value value :row row})))

(defn debit-positive-balance
  "Compute debit-positive balance from a raw TrialBalance row."
  [row]
  (let [debit (parse-amount (:debit row) "debit" row)
        credit (parse-amount (:credit row) "credit" row)]
    (- debit credit)))

(defn- ensure-string-field!
  [row field]
  (let [v (get row field)]
    (when-not (and (or (string? v) (number? v))
                   (not (str/blank? (str v))))
      (invalid! (str "Missing QBO TrialBalance " field)
                {:field field :row row}))
    (str v)))

(defn trial-balance-account-node
  "Build an evidenced ClaimNode for one QBO TrialBalance account row.

  Context keys:
    :snapshot       raw snapshot with :captured-at and optional :snapshot-id
    :row            raw TrialBalance row
    :scope          core scope map
    :claim-id       claim id string
    :assertion      optional claim assertion (default :recorded-composition)
    :claim-version  optional claim version (default qbo-trial-balance-v1)"
  [{:keys [snapshot row scope claim-id assertion claim-version]
    :or {assertion :recorded-composition}}]
  (when-not (map? row)
    (invalid! "QBO TrialBalance row must be a map" {:row row}))
  (when-not (and (string? claim-id) (not-empty claim-id))
    (invalid! "QBO claim id must be a non-empty string" {:claim-id claim-id}))
  (let [account-id (ensure-string-field! row :account-id)
        account-name (or (not-empty (str (:account-name row "")))
                         account-id)
        balance (debit-positive-balance row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :qbo-trial-balance-row
              :record-id account-id
              :record row
              :locator {:account-id account-id}})
        c (claim/claim
           {:id claim-id
            :label (str "QBO TrialBalance account " account-name)
            :value balance
            :owner :fact-contract-system
            :assertion assertion
            :scope scope
            :provenance :qbo-trial-balance
            :version (or claim-version default-claim-version)})]
    (claim/evidenced-node c [ref])))

(defn- parse-entity-amount
  [value field row]
  (cond
    (number? value) (bigdec value)
    (and (string? value) (not (str/blank? value)))
    (try
      (bigdec (str/trim value))
      (catch NumberFormatException _
        (invalid! (str "Invalid QBO JournalEntry " field)
                  {:field field :value value :row row})))
    :else
    (invalid! (str "Missing QBO JournalEntry " field)
              {:field field :value value :row row})))

(defn- parse-posting-type
  [value row]
  (case value
    "Debit" :debit
    "Credit" :credit
    (invalid! "Invalid QBO JournalEntry PostingType"
              {:posting-type value :row row})))

(defn- normalize-journal-line
  [raw-line row]
  (when-not (= "JournalEntryLineDetail" (:DetailType raw-line))
    (invalid! "Unsupported QBO JournalEntry line DetailType"
              {:detail-type (:DetailType raw-line) :line raw-line :row row}))
  (let [detail (:JournalEntryLineDetail raw-line)
        account-ref (:AccountRef detail)
        account-id (some-> (:value account-ref) str)]
    (when-not (and (string? account-id) (not-empty account-id))
      (invalid! "Missing QBO JournalEntry AccountRef value"
                {:line raw-line :row row}))
    (let [amount (parse-entity-amount (:Amount raw-line) "line Amount" raw-line)
          posting-type (parse-posting-type (:PostingType detail) raw-line)]
      (when (neg? amount)
        (invalid! "QBO JournalEntry line Amount must be non-negative"
                  {:amount amount :line raw-line}))
      {:line/account-id account-id
       :line/account-name (or (not-empty (str (:name account-ref "")))
                              account-id)
       :line/posting-type posting-type
       :line/amount amount
       :line/description (or (:Description raw-line) "")})))

(defn normalize-journal-entry
  "Normalize one raw QBO JournalEntry row into a plain accounting record.

  Raw row keys follow QBO entity naming: :Id, :TxnDate, :PrivateNote, :Line
  with :Amount, :DetailType, and :JournalEntryLineDetail. Returns a balanced
  check boolean and an EvidenceRef to the raw record; it does not decide
  whether the entry is suspicious."
  [{:keys [snapshot row]}]
  (when-not (map? row)
    (invalid! "QBO JournalEntry row must be a map" {:row row}))
  (let [entry-id (some-> (:Id row) str)]
    (when-not (and (string? entry-id) (not-empty entry-id))
      (invalid! "Missing QBO JournalEntry Id" {:row row}))
    (let [txn-date (:TxnDate row)]
      (when-not (and (string? txn-date) (not-empty txn-date))
        (invalid! "Missing QBO JournalEntry TxnDate" {:row row}))
      (let [raw-lines (:Line row)]
        (when-not (and (sequential? raw-lines) (seq raw-lines))
          (invalid! "QBO JournalEntry requires at least one Line" {:row row}))
        (let [lines (mapv #(normalize-journal-line % row) raw-lines)
              total-debit (reduce + 0M
                                  (map :line/amount
                                       (filter #(= :debit (:line/posting-type %))
                                               lines)))
              total-credit (reduce + 0M
                                   (map :line/amount
                                        (filter #(= :credit (:line/posting-type %))
                                                lines)))
              ref (evidence/evidence-ref
                   {:snapshot snapshot
                    :source :ledger
                    :source-tier :internal
                    :record-type :qbo-journal-entry
                    :record-id entry-id
                    :record row
                    :locator {:journal-entry-id entry-id}})]
          {:journal-entry/id entry-id
           :journal-entry/txn-date txn-date
           :journal-entry/memo (or (:PrivateNote row) "")
           :journal-entry/lines lines
           :journal-entry/total-debit total-debit
           :journal-entry/total-credit total-credit
           :journal-entry/balanced? (== total-debit total-credit)
           :journal-entry/evidence-ref ref})))))

(defn- normalize-customer-ref
  [row]
  (let [ref (:CustomerRef row)
        customer-id (some-> (:value ref) str)]
    (when-not (and (string? customer-id) (not-empty customer-id))
      (invalid! "Missing QBO CustomerRef value" {:row row}))
    {:customer-id customer-id
     :customer-name (or (not-empty (str (:name ref ""))) customer-id)}))

(defn- ensure-qbo-id!
  [row]
  (let [id (some-> (:Id row) str)]
    (when-not (and (string? id) (not-empty id))
      (invalid! "Missing QBO entity Id" {:row row}))
    id))

(defn- ensure-txn-date!
  [row]
  (let [txn-date (:TxnDate row)]
    (when-not (and (string? txn-date) (not-empty txn-date))
      (invalid! "Missing QBO TxnDate" {:row row}))
    txn-date))

(defn normalize-invoice
  "Normalize one raw QBO Invoice row into a plain invoice record with an
  evidence reference. Amounts are parsed to BigDecimal; malformed rows fail
  loudly."
  [{:keys [snapshot row]}]
  (when-not (map? row)
    (invalid! "QBO Invoice row must be a map" {:row row}))
  (let [invoice-id (ensure-qbo-id! row)
        txn-date (ensure-txn-date! row)
        {:keys [customer-id customer-name]} (normalize-customer-ref row)
        doc-number (or (:DocNumber row) "")
        total (parse-entity-amount (:TotalAmt row) "TotalAmt" row)
        balance (parse-entity-amount (:Balance row) "Balance" row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :qbo-invoice
              :record-id invoice-id
              :record row
              :locator (cond-> {:invoice-id invoice-id}
                         (not-empty (str doc-number))
                         (assoc :doc-number (str doc-number)))})]
    {:invoice/id invoice-id
     :invoice/doc-number (str doc-number)
     :invoice/txn-date txn-date
     :invoice/customer-id customer-id
     :invoice/customer-name customer-name
     :invoice/total total
     :invoice/balance balance
     :invoice/evidence-ref ref}))

(defn- normalize-linked-txns
  [row]
  (let [linked (:LinkedTxn row)]
    (when (and (some? linked) (not (sequential? linked)))
      (invalid! "QBO Payment LinkedTxn must be sequential" {:row row}))
    (mapv (fn [linked-txn]
            (let [txn-id (some-> (:TxnId linked-txn) str)
                  txn-type (some-> (:TxnType linked-txn) str)]
              (when-not (and (string? txn-id) (not-empty txn-id))
                (invalid! "QBO Payment LinkedTxn missing TxnId"
                          {:linked-txn linked-txn :row row}))
              (when-not (and (string? txn-type) (not-empty txn-type))
                (invalid! "QBO Payment LinkedTxn missing TxnType"
                          {:linked-txn linked-txn :row row}))
              {:linked-txn/id txn-id
               :linked-txn/type (keyword (str/lower-case txn-type))}))
          (or linked []))))

(defn normalize-payment
  "Normalize one raw QBO Payment row into a plain payment record with an
  evidence reference. Amounts are parsed to BigDecimal; linked transactions
  keep their id and normalized type; malformed rows fail loudly."
  [{:keys [snapshot row]}]
  (when-not (map? row)
    (invalid! "QBO Payment row must be a map" {:row row}))
  (let [payment-id (ensure-qbo-id! row)
        txn-date (ensure-txn-date! row)
        {:keys [customer-id customer-name]} (normalize-customer-ref row)
        total (parse-entity-amount (:TotalAmt row) "TotalAmt" row)
        unapplied (if (contains? row :UnappliedAmt)
                    (parse-entity-amount (:UnappliedAmt row) "UnappliedAmt" row)
                    0M)
        linked-txns (normalize-linked-txns row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :qbo-payment
              :record-id payment-id
              :record row
              :locator {:payment-id payment-id}})]
    {:payment/id payment-id
     :payment/txn-date txn-date
     :payment/customer-id customer-id
     :payment/customer-name customer-name
     :payment/total total
     :payment/unapplied unapplied
     :payment/linked-txns linked-txns
     :payment/evidence-ref ref}))

(defn normalize-credit-memo
  "Normalize one raw QBO CreditMemo row into a plain credit memo record with
  an evidence reference. Amounts are parsed to BigDecimal; linked transactions
  keep their id and normalized type; malformed rows fail loudly."
  [{:keys [snapshot row]}]
  (when-not (map? row)
    (invalid! "QBO CreditMemo row must be a map" {:row row}))
  (let [credit-memo-id (ensure-qbo-id! row)
        txn-date (ensure-txn-date! row)
        {:keys [customer-id customer-name]} (normalize-customer-ref row)
        doc-number (or (:DocNumber row) "")
        total (parse-entity-amount (:TotalAmt row) "TotalAmt" row)
        balance (parse-entity-amount (:Balance row) "Balance" row)
        linked-txns (normalize-linked-txns row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :qbo-credit-memo
              :record-id credit-memo-id
              :record row
              :locator (cond-> {:credit-memo-id credit-memo-id}
                         (not-empty (str doc-number))
                         (assoc :doc-number (str doc-number)))})]
    {:credit-memo/id credit-memo-id
     :credit-memo/doc-number (str doc-number)
     :credit-memo/txn-date txn-date
     :credit-memo/customer-id customer-id
     :credit-memo/customer-name customer-name
     :credit-memo/total total
     :credit-memo/balance balance
     :credit-memo/linked-txns linked-txns
     :credit-memo/evidence-ref ref}))

