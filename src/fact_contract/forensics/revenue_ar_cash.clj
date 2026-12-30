(ns fact-contract.forensics.revenue-ar-cash
  "Howard Schilit-inspired heuristic for revenue vs AR vs cash collection
  divergence.

  The pattern summarizes normalized invoices, payments, and explicit AR
  closing observations by YYYY-MM period, then emits finding candidates when
  revenue grows, AR grows materially faster, and the cash collection ratio
  deteriorates. It never concludes manipulation automatically."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]))

(def pattern-id :forensics/revenue-ar-cash-divergence)
(def pattern-version "pattern-v1")

(def pattern
  "Metadata for the revenue / AR / cash collection divergence heuristic."
  {:pattern/id pattern-id
   :pattern/version pattern-version
   :pattern/source :financial-shenanigans
   :pattern/kind :heuristic
   :pattern/question "Why is cash collection lagging revenue while AR grows faster, and what are the payment terms and collectibility?"})

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- ensure-period-token!
  [period field]
  (when-not (and (string? period)
                 (re-matches #"\d{4}-\d{2}" period))
    (invalid! (str "Invalid " field " (expected YYYY-MM)")
              {:field field :value period}))
  period)

(defn- period-of-date!
  [date]
  (when-not (and (string? date) (>= (count date) 7))
    (invalid! "Invalid txn-date for period aggregation" {:txn-date date}))
  (let [period (subs date 0 7)]
    (ensure-period-token! period "period")))

(defn- ensure-evidence-ref!
  [ref]
  (when-not (s/valid? ::claim/evidence-ref ref)
    (invalid! "Invalid AR balance evidence-ref"
              {:value ref :explain (s/explain-data ::claim/evidence-ref ref)}))
  ref)

(defn- normalize-ar-balances
  [ar-balances]
  (when-not (sequential? ar-balances)
    (invalid! "AR balances must be sequential" {:ar-balances ar-balances}))
  (reduce
   (fn [acc balance]
     (let [period (ensure-period-token! (:ar-balance/period balance)
                                        "AR balance period")
           value (:ar-balance/value balance)
           ref (:ar-balance/evidence-ref balance)]
       (when-not (number? value)
         (invalid! "AR balance value must be numeric"
                   {:balance balance}))
       (ensure-evidence-ref! ref)
       (when (contains? acc period)
         (invalid! "Duplicate AR balance period" {:period period}))
       (assoc acc period balance)))
   {}
   ar-balances))

(defn- sum-by-period
  [items date-key value-key]
  (reduce
   (fn [acc item]
     (let [period (period-of-date! (get item date-key))
           value (get item value-key)]
       (when-not (number? value)
         (invalid! "Period aggregation value must be numeric"
                   {:item item :key value-key}))
       (update acc period (fnil + 0M) value)))
   {}
   items))

(defn period-metrics
  "Aggregate normalized invoices, payments, and AR closing observations into
  period metrics ordered by YYYY-MM period. AR balance observations determine
  the period set.

  Input:
    :invoices    normalized QBO invoices
    :payments    normalized QBO payments
    :ar-balances vector of {:ar-balance/period YYYY-MM,
                            :ar-balance/value number,
                            :ar-balance/evidence-ref EvidenceRef}"
  [{:keys [invoices payments ar-balances]}]
  (when-not (sequential? invoices)
    (invalid! "Invoices must be sequential" {:invoices invoices}))
  (when-not (sequential? payments)
    (invalid! "Payments must be sequential" {:payments payments}))
  (let [ar-by-period (normalize-ar-balances ar-balances)
        revenue-by-period (sum-by-period invoices :invoice/txn-date :invoice/total)
        cash-by-period (sum-by-period payments :payment/txn-date :payment/total)]
    (->> (sort (keys ar-by-period))
         (mapv (fn [period]
                 (let [ar-balance (get ar-by-period period)
                       invoice-refs (->> invoices
                                         (filter #(= period
                                                     (period-of-date!
                                                      (:invoice/txn-date %))))
                                         (map :invoice/evidence-ref))
                       payment-refs (->> payments
                                         (filter #(= period
                                                     (period-of-date!
                                                      (:payment/txn-date %))))
                                         (map :payment/evidence-ref))
                       evidence-refs (vec (distinct
                                           (concat invoice-refs
                                                   payment-refs
                                                   [(:ar-balance/evidence-ref
                                                     ar-balance)])))]
                   {:period-metric/period period
                    :period-metric/revenue (get revenue-by-period period 0M)
                    :period-metric/cash-collected (get cash-by-period period 0M)
                    :period-metric/ar-closing (:ar-balance/value ar-balance)
                    :period-metric/evidence-refs evidence-refs}))))))

(defn- check-options!
  [{:keys [min-revenue-growth min-ar-revenue-gap min-collection-drop]
    :or {min-revenue-growth 0.0
         min-ar-revenue-gap 0.10
         min-collection-drop 0.05}}]
  (doseq [[k v] [[:min-revenue-growth min-revenue-growth]
                 [:min-ar-revenue-gap min-ar-revenue-gap]
                 [:min-collection-drop min-collection-drop]]]
    (when-not (and (number? v) (not (neg? v)))
      (invalid! (str k " must be a non-negative number") {k v})))
  {:min-revenue-growth (double min-revenue-growth)
   :min-ar-revenue-gap (double min-ar-revenue-gap)
   :min-collection-drop (double min-collection-drop)})

(defn- growth-rate
  [previous current]
  (when (and (number? previous) (number? current) (pos? previous))
    (let [p (double previous)
          c (double current)]
      (/ (- c p) p))))

(defn- collection-ratio
  [cash-collected revenue]
  (when (and (number? cash-collected) (number? revenue) (pos? revenue))
    (/ (double cash-collected) (double revenue))))

(defn- metric-finding
  [previous current rule options]
  (let [prev-period (:period-metric/period previous)
        curr-period (:period-metric/period current)
        prev-revenue (:period-metric/revenue previous)
        curr-revenue (:period-metric/revenue current)
        prev-ar (:period-metric/ar-closing previous)
        curr-ar (:period-metric/ar-closing current)
        prev-cash (:period-metric/cash-collected previous)
        curr-cash (:period-metric/cash-collected current)
        revenue-growth (growth-rate prev-revenue curr-revenue)
        ar-growth (growth-rate prev-ar curr-ar)
        prev-ratio (collection-ratio prev-cash prev-revenue)
        curr-ratio (collection-ratio curr-cash curr-revenue)]
    (when (and revenue-growth ar-growth prev-ratio curr-ratio)
      (let [rev-g (double revenue-growth)
            ar-g (double ar-growth)
            prev-r (double prev-ratio)
            curr-r (double curr-ratio)]
        (when (and (> rev-g (:min-revenue-growth options))
                   (>= (- ar-g rev-g) (:min-ar-revenue-gap options))
                   (>= (- prev-r curr-r) (:min-collection-drop options)))
          (let [prev-pct (* 100.0 rev-g)
                ar-pct (* 100.0 ar-g)
                prev-ratio-pct (* 100.0 prev-r)
                curr-ratio-pct (* 100.0 curr-r)]
            (claim/finding
             {:id (str prev-period "->" curr-period "|" pattern-id "|" pattern-version)
              :type :revenue-ar-cash-divergence
              :message (format (str "Revenue grew %.1f%% (%s to %s), while AR grew %.1f%% "
                                    "and cash collection ratio fell from %.1f%% to %.1f%%.")
                               prev-pct prev-period curr-period ar-pct
                               prev-ratio-pct curr-ratio-pct)
              :rule rule
              :question (format (str "Why is cash collection lagging revenue (%s to %s): "
                                     "AR grew %.1f%% while cash collection ratio fell "
                                     "from %.1f%% to %.1f%%? What are the payment terms "
                                     "and collectibility?")
                                prev-period curr-period ar-pct
                                prev-ratio-pct curr-ratio-pct)
              :evidence-refs (vec (distinct
                                   (concat (:period-metric/evidence-refs previous)
                                           (:period-metric/evidence-refs current))))
              :status :open})))))))

(defn divergence-findings
  "Return finding candidates for adjacent periods where revenue grows, AR
  grows at least :min-ar-revenue-gap faster than revenue, and the cash
  collection ratio falls by at least :min-collection-drop.

  Options (all non-negative):
    :min-revenue-growth   default 0.0
    :min-ar-revenue-gap   default 0.10
    :min-collection-drop  default 0.05"
  [data options]
  (let [opts (check-options! options)
        metrics (period-metrics data)
        rule (claim/rule {:id pattern-id
                          :version pattern-version
                          :params opts})]
    (->> (partition 2 1 metrics)
         (keep (fn [[previous current]]
                 (metric-finding previous current rule opts)))
         vec)))
