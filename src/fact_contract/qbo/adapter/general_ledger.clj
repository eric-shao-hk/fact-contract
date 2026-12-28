(ns fact-contract.qbo.adapter.general-ledger
  "Normalize QBO GeneralLedger report rows into balanced domain entries.

  The GL report is organized by account and each row is one-sided. Rows are
  grouped by (transaction type, transaction id), then converted from QBO's
  normal-balance-signed amount to positive amount + debit/credit posting
  using the account's normal balance.

  Beginning Balance rows are not postings; they are extracted separately as
  opening-account-balances (debit-positive) so closing balances can include
  them without pretending they are transactions. Zero-amount rows are not
  postings. Groups that cannot become a valid balanced entry are reported
  as explicit exceptions instead of being guessed or silently dropped."
  (:require
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter :as adapter]
   [fact-contract.qbo.report :as report]))

;; ==========
;; Extract one-sided transaction rows from the nested GL report

(defn- data-row? [node]
  (and (= "Data" (:type node))
       (seq (:ColData node))))

(defn- walk-sections [node inherited-account-id out]
  (cond
    (data-row? node)
    (let [cells (vec (:ColData node))
          cell-value (fn [index] (:value (nth cells index nil)))
          transaction-type (cell-value 1)
          date (cell-value 0)]
      (cond
        (= "Beginning Balance" date)
        (swap! out conj
               {:row-kind :opening
                :account-id inherited-account-id
                :amount-raw (cell-value 7)})

        (not (adapter/blank-value? transaction-type))
        (swap! out conj
               {:row-kind :transaction
                :account-id inherited-account-id
                :date date
                :transaction-type (str transaction-type)
                :transaction-id (some-> (nth cells 1 nil) :id str)
                :amount-raw (cell-value 6)})))

    (or (:Header node) (:Summary node))
    (let [header-id (some-> node :Header :ColData first :id str)
          next-account-id (if (adapter/blank-value? header-id)
                            inherited-account-id
                            header-id)]
      (doseq [child (get-in node [:Rows :Row])]
        (walk-sections child next-account-id out)))

    :else nil))

(defn- gl-rows [raw-general-ledger]
  (let [out (atom [])]
    (doseq [section (get-in raw-general-ledger [:Rows :Row])]
      (walk-sections section nil out))
    @out))

;; ==========
;; Convert rows to one balanced entry per transaction

(defn- opposite-posting-type [posting-type]
  (if (= :debit posting-type) :credit :debit))

(defn- posting-from-signed-amount [normal-balance amount]
  (if (pos? amount)
    {:posting-type normal-balance
     :amount amount}
    {:posting-type (opposite-posting-type normal-balance)
     :amount (- amount)}))

(defn- normalize-row [account-normal-balances row-index row]
  (let [{:keys [account-id amount-raw]} row
        amount (adapter/parse-money amount-raw)]
    (cond
      (nil? amount)
      {:exception {:type :invalid-gl-amount
                   :row-index row-index}}

      (zero? amount)
      nil

      (adapter/blank-value? account-id)
      {:exception {:type :missing-account-id
                   :row-index row-index}}

      :else
      (let [normal-balance (get account-normal-balances account-id)]
        (if (nil? normal-balance)
          {:exception {:type :missing-account-classification
                       :account-id account-id
                       :row-index row-index}}
          {:line (assoc (posting-from-signed-amount normal-balance amount)
                        :account-id account-id)})))))

(defn- normalize-group
  [account-normal-balances accounting-system accounting-tenant
   [gl-transaction-type transaction-id] rows]
  (let [base {:gl-transaction-type gl-transaction-type
              :transaction-id transaction-id}
        mapping (report/accounting-record-query-for-gl-row
                 {:transaction-type gl-transaction-type})
        dates (vec (sort (distinct (keep :date rows))))]
    (cond
      (adapter/blank-value? transaction-id)
      {:exceptions [(merge base {:type :missing-transaction-id})]}

      (nil? mapping)
      {:exceptions [(merge base {:type :unknown-transaction-type})]}

      (empty? dates)
      {:exceptions [(merge base {:type :missing-transaction-date})]}

      (not= 1 (count dates))
      {:exceptions [(merge base {:type :mixed-transaction-dates
                                 :dates dates})]}

      :else
      (let [row-results (map-indexed
                         (fn [row-index row]
                           (let [result (normalize-row account-normal-balances row-index row)]
                             (if-let [exception (:exception result)]
                               {:exception (merge base exception)}
                               result)))
                         rows)
            exceptions (vec (keep :exception row-results))
            lines (vec (keep :line row-results))]
        (cond
          (seq exceptions)
          {:exceptions exceptions}

          (< (count lines) 2)
          {:exceptions [(merge base {:type :too-few-posting-lines
                                     :posting-count (count lines)})]}

          :else
          (let [debits (reduce + 0M
                               (map :amount
                                    (filter #(= :debit (:posting-type %)) lines)))
                credits (reduce + 0M
                                (map :amount
                                     (filter #(= :credit (:posting-type %)) lines)))]
            (if (not= debits credits)
              {:exceptions [(merge base {:type :unbalanced-gl-transaction
                                         :debits debits
                                         :credits credits})]}
              (let [entry
                    {:accounting-record-ref
                     {:accounting-system accounting-system
                      :accounting-tenant accounting-tenant
                      :accounting-record-type (:accounting-record-type mapping)
                      :accounting-record-id transaction-id}
                     :txn-date (first dates)
                     :entry-lines
                     (vec (map-indexed
                           (fn [index line]
                             (assoc line :line-id (str "gl-line-" (inc index))))
                           lines))}
                    {:keys [accepted? reasons]} (domain/accept-entry entry)]
                (if accepted?
                  {:entry entry}
                  {:exceptions [(merge base {:type :invalid-normalized-entry
                                             :reasons reasons})]})))))))))

(defn- normalize-opening-row
  [account-normal-balances accounting-system accounting-tenant row-index row]
  (let [{:keys [account-id amount-raw]} row
        amount (adapter/parse-money amount-raw)]
    (cond
      (nil? amount)
      {:exception {:type :invalid-opening-balance
                   :row-index row-index}}

      (adapter/blank-value? account-id)
      {:exception {:type :missing-account-id
                   :context :opening-balance
                   :row-index row-index}}

      :else
      (let [normal-balance (get account-normal-balances account-id)]
        (if (nil? normal-balance)
          {:exception {:type :missing-account-classification
                       :context :opening-balance
                       :account-id account-id
                       :row-index row-index}}
          {:key [accounting-system accounting-tenant account-id]
           :amount (if (= :debit normal-balance) amount (- amount))
           :row-index row-index})))))

(defn- normalize-opening-rows
  [opening-rows account-normal-balances accounting-system accounting-tenant]
  (let [parsed (map-indexed
                (fn [index row]
                  (normalize-opening-row account-normal-balances
                                         accounting-system accounting-tenant
                                         index row))
                opening-rows)
        row-exceptions (keep :exception parsed)
        entries (filter :key parsed)
        duplicates (->> entries
                        (group-by :key)
                        (filter (fn [[_ group]] (< 1 (count group))))
                        (map (fn [[ledger-account-key group]]
                               {:type :duplicate-opening-balance
                                :ledger-account-key ledger-account-key
                                :row-indexes (mapv :row-index group)}))
                        (sort-by #(pr-str (:ledger-account-key %)))
                        vec)
        duplicate-keys (set (map :ledger-account-key duplicates))
        opening-account-balances
        (into {}
              (comp (remove #(contains? duplicate-keys (:key %)))
                    (map (juxt :key :amount)))
              entries)]
    {:opening-account-balances opening-account-balances
     :exceptions (vec (concat row-exceptions duplicates))}))

(defn general-ledger->entries
  "Convert a raw QBO GeneralLedger report to normalized domain entries and
  opening account balances.

  account-normal-balances maps QBO account ids to :debit or :credit normal
  balance (see fact-contract.qbo.adapter.account/normal-balances).

  Returns {:entries [entry ...]
           :opening-account-balances {ledger-account-key decimal}
           :exceptions [ ... ]}.

  Entries are valid under domain/accept-entry. Opening balances are
  debit-positive and come from Beginning Balance rows, not synthetic
  entries. Groups or opening rows that cannot be normalized are omitted and
  reported in :exceptions."
  [raw-general-ledger account-normal-balances accounting-system accounting-tenant]
  (let [all-rows (gl-rows raw-general-ledger)
        rows (filter #(= :transaction (:row-kind %)) all-rows)
        opening-rows (filter #(= :opening (:row-kind %)) all-rows)
        groups (->> rows
                    (group-by (juxt :transaction-type :transaction-id))
                    (sort-by (comp pr-str key)))
        entries-result
        (reduce (fn [result [[gl-type transaction-id] group-rows]]
                  (let [{:keys [entry exceptions]}
                        (normalize-group account-normal-balances
                                         accounting-system
                                         accounting-tenant
                                         [gl-type transaction-id]
                                         group-rows)]
                    (cond-> result
                      entry (update :entries conj entry)
                      (seq exceptions) (update :exceptions into exceptions))))
                {:entries []
                 :exceptions []}
                groups)
        opening-result (normalize-opening-rows opening-rows
                                               account-normal-balances
                                               accounting-system
                                               accounting-tenant)]
    {:entries (:entries entries-result)
     :opening-account-balances (:opening-account-balances opening-result)
     :exceptions (vec (concat (:exceptions entries-result)
                              (:exceptions opening-result)))}))
