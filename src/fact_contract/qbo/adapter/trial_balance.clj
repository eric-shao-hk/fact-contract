(ns fact-contract.qbo.adapter.trial-balance
  "Normalize the QBO TrialBalance report view into core reported-account-balances.

  This is report-view adapter work, not inference: it does not decide which
  accounts belong to a statement figure or what the expected population is.

  The report's GrandTotal section row is not an account and is ignored.
  Malformed rows, invalid amounts and duplicate account keys are returned
  as explicit exceptions instead of being silently dropped."
  (:require
   [fact-contract.qbo.adapter :as adapter]))

(defn- parse-trial-balance-row
  [accounting-system accounting-tenant row-index row]
  (if (nil? (:ColData row))
    (if (= "Section" (:type row))
      nil
      {:exception {:type :invalid-trial-balance-row
                   :row-index row-index
                   :reasons [:missing-col-data]}})
    (let [cells (vec (:ColData row))
          [account-cell debit-cell credit-cell] cells
          account-id (when (map? account-cell) (:id account-cell))
          debit (adapter/parse-money (:value debit-cell))
          credit (adapter/parse-money (:value credit-cell))
          reasons (cond-> []
                    (not= 3 (count cells))
                    (conj :unexpected-column-count)

                    (adapter/blank-value? account-id)
                    (conj :missing-account-id)

                    (or (nil? debit) (nil? credit))
                    (conj :invalid-amount))]
      (if (seq reasons)
        {:exception {:type :invalid-trial-balance-row
                     :row-index row-index
                     :reasons reasons}}
        {:key [accounting-system accounting-tenant (str account-id)]
         :amount (- debit credit)
         :row-index row-index}))))

(defn- duplicate-trial-balance-exceptions
  [entries]
  (->> entries
       (group-by :key)
       (filter (fn [[_ group]] (< 1 (count group))))
       (map (fn [[ledger-account-key group]]
              {:type :duplicate-trial-balance-account
               :ledger-account-key ledger-account-key
               :row-indexes (mapv :row-index group)}))
       (sort-by #(pr-str (:ledger-account-key %)))
       vec))

(defn trial-balance->reported-account-balances
  "Convert a raw QBO TrialBalance report to the core debit-positive map.

  Returns {:reported-account-balances {ledger-account-key decimal}
           :exceptions [ ... ]}.

  Debit is positive and credit is negative. If a row has both columns, the
  amount is debit minus credit. Rows that cannot be normalized and duplicate
  account keys are reported in :exceptions; conflicted duplicate keys are
  left out of the balances map."
  [raw-trial-balance accounting-system accounting-tenant]
  (let [rows (get-in raw-trial-balance [:Rows :Row])
        parsed (->> rows
                    (map-indexed (fn [row-index row]
                                   (parse-trial-balance-row
                                    accounting-system accounting-tenant
                                    row-index row)))
                    (remove nil?)
                    vec)
        row-exceptions (keep :exception parsed)
        entries (filter :key parsed)
        duplicate-exceptions (duplicate-trial-balance-exceptions entries)
        duplicate-keys (set (map :ledger-account-key duplicate-exceptions))
        balances (into {}
                       (comp (remove #(contains? duplicate-keys (:key %)))
                             (map (juxt :key :amount)))
                       entries)]
    {:reported-account-balances balances
     :exceptions (vec (concat row-exceptions duplicate-exceptions))}))
