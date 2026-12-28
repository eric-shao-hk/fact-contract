(ns fact-contract.qbo.normalize
  "Normalize QBO evidence snapshot views into core domain inputs.

  This is adapter work, not inference: it converts one raw QBO view at a
  time without deciding statement-figure account groupings or claims.

    Account master -> accounts
    TrialBalance   -> reported-account-balances (debit-positive)

  Report furniture such as the TrialBalance GrandTotal section row is not
  an account and is ignored. Malformed rows, invalid amounts and duplicate
  account keys are returned as explicit exceptions instead of being
  silently dropped."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as string]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter :as adapter]
   [fact-contract.qbo.snapshot :as snapshot]))

(defn- blank? [value]
  (or (nil? value)
      (string/blank? (str value))))

(defn- parse-money
  "Parse a QBO money cell. Blank cells are zero; unparseable values are nil."
  [value]
  (if (blank? value)
    0M
    (try
      (bigdec (string/trim (str value)))
      (catch NumberFormatException _
        nil))))

(defn snapshot->accounts
  "Normalize the snapshot's raw QBO Account master to core accounts, keyed
  by ledger-account-key."
  [snap]
  (when-not (s/valid? ::snapshot/snapshot snap)
    (throw (ex-info "Invalid QBO snapshot"
                    {:type :invalid-snapshot})))
  (let [accounts (adapter/accounts->domain
                  (get-in snap [:raw :accounts :QueryResponse :Account])
                  (:accounting-tenant snap))]
    (when-not (s/valid? ::domain/accounts accounts)
      (throw (ex-info "Invalid normalized accounts"
                      {:type :invalid-accounts})))
    accounts))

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
          debit (parse-money (:value debit-cell))
          credit (parse-money (:value credit-cell))
          reasons (cond-> []
                    (not= 3 (count cells))
                    (conj :unexpected-column-count)

                    (blank? account-id)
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

(defn normalize-snapshot
  "Normalize the Account master and TrialBalance views of one snapshot.

  Returns the core inputs plus any normalization exceptions. This does not
  infer ledger-account-keys or expected-account-population; those remain
  explicit claims supplied by management or later QBO inference."
  [snap]
  (when-not (s/valid? ::snapshot/snapshot snap)
    (throw (ex-info "Invalid QBO snapshot"
                    {:type :invalid-snapshot})))
  (let [accounts (snapshot->accounts snap)
        trial-balance (trial-balance->reported-account-balances
                       (get-in snap [:raw :trial-balance])
                       (:accounting-system snap)
                       (:accounting-tenant snap))]
    {:accounts accounts
     :reported-account-balances (:reported-account-balances trial-balance)
     :exceptions (:exceptions trial-balance)}))
