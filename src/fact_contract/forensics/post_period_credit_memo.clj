(ns fact-contract.forensics.post-period-credit-memo
  "Howard Schilit-inspired heuristic for post-period credit memos against
  period-end invoices.

  A credit memo issued shortly after period end and linked to an invoice issued
  shortly before period end is a classic revenue reversal / channel-stuffing
  question. This pattern returns finding candidates with evidence refs and a
  management question; it never concludes manipulation automatically."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as str]
   [fact-contract.core.claim :as claim])
  (:import
   (java.time LocalDate)
   (java.time.format DateTimeParseException)
   (java.time.temporal ChronoUnit)))

(def pattern-id :forensics/post-period-credit-memo)
(def pattern-version "pattern-v1")

(def pattern
  "Metadata for the post-period credit memo against period-end invoice pattern."
  {:pattern/id pattern-id
   :pattern/version pattern-version
   :pattern/source :financial-shenanigans
   :pattern/kind :heuristic
   :pattern/question "Why was a credit memo issued after period end against a period-end invoice? Was it a return, allowance, billing error, or revenue reversal?"})

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- parse-date!
  [value field]
  (try
    (LocalDate/parse value)
    (catch DateTimeParseException _
      (invalid! (str "Invalid " field " date")
                {:field field :value value}))))

(defn- check-options!
  [{:keys [period-end lookahead-days invoice-window-days min-amount]
    :or {lookahead-days 30
         invoice-window-days 7
         min-amount 0M}}]
  (when-not (and (string? period-end) (not-empty period-end))
    (invalid! "Pattern requires :period-end date" {:period-end period-end}))
  (parse-date! period-end "period-end")
  (when-not (and (int? lookahead-days) (not (neg? lookahead-days)))
    (invalid! ":lookahead-days must be a non-negative integer"
              {:lookahead-days lookahead-days}))
  (when-not (and (int? invoice-window-days) (not (neg? invoice-window-days)))
    (invalid! ":invoice-window-days must be a non-negative integer"
              {:invoice-window-days invoice-window-days}))
  (when-not (and (number? min-amount) (not (neg? min-amount)))
    (invalid! ":min-amount must be non-negative" {:min-amount min-amount}))
  {:period-end period-end
   :lookahead-days lookahead-days
   :invoice-window-days invoice-window-days
   :min-amount min-amount})

(defn- ensure-evidence-ref!
  [ref label]
  (when-not (s/valid? ::claim/evidence-ref ref)
    (invalid! (str "Invalid evidence-ref for " label)
              {:label label :value ref
               :explain (s/explain-data ::claim/evidence-ref ref)}))
  ref)

(defn- ensure-invoice!
  [invoice]
  (when-not (map? invoice)
    (invalid! "Invoice must be a map" {:invoice invoice}))
  (doseq [k [:invoice/id :invoice/txn-date]]
    (when-not (and (string? (get invoice k)) (not-empty (get invoice k)))
      (invalid! "Invoice is missing required field"
                {:field k :invoice invoice})))
  (ensure-evidence-ref! (:invoice/evidence-ref invoice) "invoice")
  invoice)

(defn- ensure-credit-memo!
  [credit-memo]
  (when-not (map? credit-memo)
    (invalid! "Credit memo must be a map" {:credit-memo credit-memo}))
  (doseq [k [:credit-memo/id :credit-memo/txn-date]]
    (when-not (and (string? (get credit-memo k)) (not-empty (get credit-memo k)))
      (invalid! "Credit memo is missing required field"
                {:field k :credit-memo credit-memo})))
  (when-not (number? (:credit-memo/total credit-memo))
    (invalid! "Credit memo total must be numeric"
              {:credit-memo credit-memo}))
  (ensure-evidence-ref! (:credit-memo/evidence-ref credit-memo) "credit memo")
  (when-not (sequential? (:credit-memo/linked-txns credit-memo))
    (invalid! "Credit memo linked-txns must be sequential"
              {:credit-memo credit-memo}))
  credit-memo)

(defn- invoice-index
  [invoices]
  (reduce (fn [acc invoice]
            (let [invoice (ensure-invoice! invoice)
                  id (:invoice/id invoice)]
              (when (contains? acc id)
                (invalid! "Duplicate invoice id" {:invoice-id id}))
              (assoc acc id invoice)))
          {}
          invoices))

(defn- linked-invoice-ids
  [credit-memo]
  (->> (:credit-memo/linked-txns credit-memo)
       (filter #(= :invoice (:linked-txn/type %)))
       (map :linked-txn/id)
       (filter string?)
       vec))

(defn- matching-period-invoices
  [invoices invoice-ids period-end invoice-window-days]
  (->> invoice-ids
       (keep (fn [invoice-id]
               (when-let [invoice (get invoices invoice-id)]
                 (let [invoice-date (parse-date! (:invoice/txn-date invoice)
                                                 "invoice TxnDate")
                       days-before (.between ChronoUnit/DAYS
                                             invoice-date
                                             period-end)]
                   (when (<= 0 days-before invoice-window-days)
                     invoice)))))
       vec))

(defn- finding
  [credit-memo linked-invoices period-end opts days-after rule]
  (let [cm-id (:credit-memo/id credit-memo)
        cm-amount (:credit-memo/total credit-memo)
        invoice-ids (mapv :invoice/id linked-invoices)
        invoice-list (str/join ", " invoice-ids)
        evidence-refs (vec (distinct
                            (cons (:credit-memo/evidence-ref credit-memo)
                                  (map :invoice/evidence-ref linked-invoices))))]
    (claim/finding
     {:id (str cm-id "|" pattern-id "|" pattern-version)
      :type :post-period-credit-memo
      :message (str "Credit memo " cm-id " for " cm-amount
                    " was issued " days-after
                    " day(s) after period end " period-end
                    " and linked to period-end invoice(s) " invoice-list ".")
      :rule rule
      :question (str "Why was credit memo " cm-id " for " cm-amount
                     " issued " days-after
                     " day(s) after period end " period-end
                     " against period-end invoice(s) " invoice-list
                     "? Was this a return, allowance, billing error, or revenue reversal?")
      :evidence-refs evidence-refs
      :status :open})))

(defn post-period-credit-memo-findings
  "Return finding candidates for positive credit memos issued
  1..:lookahead-days after :period-end that link to invoices dated
  0..:invoice-window-days before :period-end with total >= :min-amount.

  Input:
    :invoices      normalized QBO invoices
    :credit-memos  normalized QBO credit memos

  Options:
    :period-end            ISO date string (required)
    :lookahead-days        default 30
    :invoice-window-days   default 7
    :min-amount            default 0M"
  [{:keys [invoices credit-memos]} options]
  (when-not (sequential? invoices)
    (invalid! "Invoices must be sequential" {:invoices invoices}))
  (when-not (sequential? credit-memos)
    (invalid! "Credit memos must be sequential" {:credit-memos credit-memos}))
  (let [opts (check-options! options)
        period-end (parse-date! (:period-end opts) "period-end")
        invoices-by-id (invoice-index invoices)
        rule (claim/rule {:id pattern-id
                          :version pattern-version
                          :params opts})]
    (->> credit-memos
         (keep (fn [credit-memo]
                 (let [credit-memo (ensure-credit-memo! credit-memo)
                       cm-date (parse-date! (:credit-memo/txn-date credit-memo)
                                            "credit memo TxnDate")
                       days-after (.between ChronoUnit/DAYS period-end cm-date)
                       cm-total (:credit-memo/total credit-memo)]
                   (when (and (<= 1 days-after (:lookahead-days opts))
                              (pos? cm-total)
                              (>= cm-total (:min-amount opts)))
                     (let [invoice-ids (linked-invoice-ids credit-memo)
                           linked (matching-period-invoices
                                   invoices-by-id
                                   invoice-ids
                                   period-end
                                   (:invoice-window-days opts))]
                       (when (seq linked)
                         (finding credit-memo linked (:period-end opts)
                                  opts days-after rule)))))))
         vec)))
