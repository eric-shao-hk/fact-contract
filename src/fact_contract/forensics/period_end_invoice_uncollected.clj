(ns fact-contract.forensics.period-end-invoice-uncollected
  "Howard Schilit-inspired heuristic for period-end invoices with no linked
  post-period payment.

  The pattern finds invoices issued near period end with an open balance and no
  linked payment in the post-period collection window. It emits finding
  candidates about collection and collectibility; it never concludes fraud or
  accounting error automatically."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim])
  (:import
   (java.time LocalDate)
   (java.time.format DateTimeParseException)
   (java.time.temporal ChronoUnit)))

(def pattern-id :forensics/period-end-invoice-uncollected)
(def pattern-version "pattern-v1")

(def pattern
  "Metadata for the uncollected period-end invoice heuristic."
  {:pattern/id pattern-id
   :pattern/version pattern-version
   :pattern/source :financial-shenanigans
   :pattern/kind :heuristic
   :pattern/question "Why has this period-end invoice not been collected within the post-period window? What are the payment terms, customer acceptance, and collectibility?"})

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
  [{:keys [period-end invoice-window-days collection-window-days min-open-balance]
    :or {invoice-window-days 7
         collection-window-days 30
         min-open-balance 0M}}]
  (when-not (and (string? period-end) (not-empty period-end))
    (invalid! "Pattern requires :period-end date" {:period-end period-end}))
  (parse-date! period-end "period-end")
  (when-not (and (int? invoice-window-days) (not (neg? invoice-window-days)))
    (invalid! ":invoice-window-days must be a non-negative integer"
              {:invoice-window-days invoice-window-days}))
  (when-not (and (int? collection-window-days)
                 (not (neg? collection-window-days)))
    (invalid! ":collection-window-days must be a non-negative integer"
              {:collection-window-days collection-window-days}))
  (when-not (and (number? min-open-balance)
                 (not (neg? min-open-balance)))
    (invalid! ":min-open-balance must be non-negative"
              {:min-open-balance min-open-balance}))
  {:period-end period-end
   :invoice-window-days invoice-window-days
   :collection-window-days collection-window-days
   :min-open-balance min-open-balance})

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
  (when-not (number? (:invoice/balance invoice))
    (invalid! "Invoice balance must be numeric" {:invoice invoice}))
  (ensure-evidence-ref! (:invoice/evidence-ref invoice) "invoice")
  invoice)

(defn- ensure-payment!
  [payment]
  (when-not (map? payment)
    (invalid! "Payment must be a map" {:payment payment}))
  (doseq [k [:payment/id :payment/txn-date]]
    (when-not (and (string? (get payment k)) (not-empty (get payment k)))
      (invalid! "Payment is missing required field"
                {:field k :payment payment})))
  (when-not (sequential? (:payment/linked-txns payment))
    (invalid! "Payment linked-txns must be sequential" {:payment payment}))
  (ensure-evidence-ref! (:payment/evidence-ref payment) "payment")
  payment)

(defn- linked-invoice-ids
  [payment]
  (->> (:payment/linked-txns payment)
       (filter #(= :invoice (:linked-txn/type %)))
       (map :linked-txn/id)
       (filter string?)
       set))

(defn- post-period-payments-by-invoice
  [payments period-end collection-window-days]
  (reduce
   (fn [acc payment]
     (let [payment (ensure-payment! payment)
           payment-date (parse-date! (:payment/txn-date payment)
                                     "payment TxnDate")
           days-after (.between ChronoUnit/DAYS period-end payment-date)]
       (if (and (<= 1 days-after collection-window-days)
                (not (neg? days-after)))
         (reduce (fn [m invoice-id]
                   (update m invoice-id (fnil conj []) payment))
                 acc
                 (linked-invoice-ids payment))
         acc)))
   {}
   payments))

(defn- finding
  [invoice period-end options days-before rule]
  (let [invoice-id (:invoice/id invoice)
        balance (:invoice/balance invoice)
        invoice-date (:invoice/txn-date invoice)
        collection-window-days (:collection-window-days options)]
    (claim/finding
     {:id (str invoice-id "|" pattern-id "|" pattern-version)
      :type :period-end-invoice-uncollected
      :message (str "Period-end invoice " invoice-id
                    " (dated " invoice-date
                    ", " days-before " day(s) before period end " period-end
                    ") has open balance " balance
                    " and no linked payment in the "
                    collection-window-days
                    " day(s) after period end.")
      :rule rule
      :question (str "Why has period-end invoice " invoice-id
                     " for " balance
                     " dated " invoice-date
                     " not been collected within " collection-window-days
                     " day(s) after period end " period-end
                     "? What are the payment terms, customer acceptance, and collectibility?")
      :evidence-refs [(:invoice/evidence-ref invoice)]
      :status :open})))

(defn uncollected-findings
  "Return finding candidates for invoices dated 0..:invoice-window-days before
  :period-end with open balance > 0 and >= :min-open-balance that have no
  linked payment dated 1..:collection-window-days after :period-end.

  Input:
    :invoices normalized QBO invoices
    :payments normalized QBO payments

  Options:
    :period-end              ISO date string (required)
    :invoice-window-days     default 7
    :collection-window-days  default 30
    :min-open-balance        default 0M"
  [{:keys [invoices payments]} options]
  (when-not (sequential? invoices)
    (invalid! "Invoices must be sequential" {:invoices invoices}))
  (when-not (sequential? payments)
    (invalid! "Payments must be sequential" {:payments payments}))
  (let [opts (check-options! options)
        period-end (parse-date! (:period-end opts) "period-end")
        payments-by-invoice (post-period-payments-by-invoice
                             payments
                             period-end
                             (:collection-window-days opts))
        rule (claim/rule {:id pattern-id
                          :version pattern-version
                          :params opts})]
    (->> invoices
         (keep (fn [invoice]
                 (let [invoice (ensure-invoice! invoice)
                       invoice-date (parse-date! (:invoice/txn-date invoice)
                                                 "invoice TxnDate")
                       days-before (.between ChronoUnit/DAYS invoice-date period-end)
                       balance (:invoice/balance invoice)]
                   (when (and (<= 0 days-before (:invoice-window-days opts))
                              (> balance 0)
                              (>= balance (:min-open-balance opts))
                              (empty? (get payments-by-invoice
                                           (:invoice/id invoice) [])))
                     (finding invoice (:period-end opts) opts days-before rule)))))
         vec)))
