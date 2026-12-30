(ns fact-contract.forensics.manual-journal-entry
  "Howard Schilit-inspired forensic patterns over normalized manual journal
  entries.

  The first pattern flags manual journal entries posted near period end with a
  round total amount. It emits finding candidates and management questions; it
  never concludes fraud or accounting error automatically."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim])
  (:import
   (java.time LocalDate)
   (java.time.format DateTimeParseException)
   (java.time.temporal ChronoUnit)))

(def pattern-id :forensics/period-end-manual-je)
(def pattern-version "pattern-v1")

(def pattern
  "Metadata for the period-end round-amount manual journal entry pattern."
  {:pattern/id pattern-id
   :pattern/version pattern-version
   :pattern/source :financial-shenanigans
   :pattern/kind :heuristic
   :pattern/question "Why was this manual journal entry posted near period end, and what support and approval exist?"})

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

(defn- ensure-entry!
  [entry]
  (when-not (map? entry)
    (invalid! "Normalized journal entry must be a map" {:entry entry}))
  (doseq [k [:journal-entry/id :journal-entry/txn-date
             :journal-entry/total-debit :journal-entry/evidence-ref]]
    (when-not (contains? entry k)
      (invalid! "Normalized journal entry is missing required keys"
                {:missing k :entry entry})))
  (when-not (s/valid? ::claim/evidence-ref (:journal-entry/evidence-ref entry))
    (invalid! "Journal entry evidence-ref is invalid"
              {:entry entry}))
  entry)

(defn- days-before-period-end
  [txn-date period-end]
  (.between ChronoUnit/DAYS (parse-date! txn-date "TxnDate") period-end))

(defn- round-amount?
  [amount round-unit]
  (and (number? amount)
       (> amount 0)
       (zero? (.remainder (bigdec amount) (bigdec round-unit)))))

(defn- check-options!
  [{:keys [period-end window-days round-unit min-amount]
    :or {window-days 3
         round-unit 1000M
         min-amount 0M}}]
  (when-not (and (string? period-end) (not-empty period-end))
    (invalid! "Pattern requires :period-end date" {:period-end period-end}))
  (parse-date! period-end "period-end")
  (when-not (and (int? window-days) (not (neg? window-days)))
    (invalid! ":window-days must be a non-negative integer" {:window-days window-days}))
  (when-not (and (number? round-unit) (pos? round-unit))
    (invalid! ":round-unit must be a positive number" {:round-unit round-unit}))
  (when-not (and (number? min-amount) (not (neg? min-amount)))
    (invalid! ":min-amount must be non-negative" {:min-amount min-amount}))
  {:period-end period-end
   :window-days window-days
   :round-unit round-unit
   :min-amount min-amount})

(defn- finding
  [entry rule options days-before]
  (let [entry-id (:journal-entry/id entry)
        amount (:journal-entry/total-debit entry)
        period-end (:period-end options)
        message (str "Manual journal entry " entry-id
                     " for " amount
                     " was posted " days-before
                     " day(s) before period end " period-end
                     " with a round amount.")]
    (claim/finding
     {:id (str entry-id "|" pattern-id "|" pattern-version)
      :type :period-end-round-manual-je
      :message message
      :rule rule
      :question (str "Why was manual journal entry " entry-id
                     " for " amount
                     " posted " days-before
                     " day(s) before period end " period-end
                     ", and what support and approval exist?")
      :evidence-refs [(:journal-entry/evidence-ref entry)]
      :status :open})))

(defn period-end-findings
  "Return finding candidates for normalized manual journal entries posted
  within :window-days of :period-end (including period end) whose total debit
  is at least :min-amount and is a round multiple of :round-unit.

  Options:
    :period-end  ISO date string (required)
    :window-days non-negative integer (default 3)
    :round-unit  positive number (default 1000M)
    :min-amount  non-negative number (default 0M)"
  [entries options]
  (let [opts (check-options! options)
        entries (mapv ensure-entry! entries)
        end-date (parse-date! (:period-end opts) "period-end")
        rule (claim/rule {:id pattern-id
                          :version pattern-version
                          :params (select-keys opts [:period-end :window-days
                                                     :round-unit :min-amount])})]
    (->> entries
         (keep (fn [entry]
                 (let [days (days-before-period-end (:journal-entry/txn-date entry)
                                                   end-date)
                       amount (:journal-entry/total-debit entry)]
                   (when (and (<= 0 days (:window-days opts))
                              (>= amount (:min-amount opts))
                              (round-amount? amount (:round-unit opts)))
                     (finding entry rule opts days)))))
         vec)))
