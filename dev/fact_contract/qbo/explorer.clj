(ns fact-contract.qbo.explorer
  "REPL helpers for exploring the QuickBooks Online sandbox.
   Load with: clojure -M:dev"
  (:require
   [fact-contract.qbo.config :as config]
   [fact-contract.qbo.session :as session]
   [hato.client :as http]))

(defn query
  "Run a QBO query through the session (refreshes the access token)."
  [q]
  (session/query q))

(defn report
  "Fetch a QBO Reports API report for the sandbox company.
   report-name examples: \"GeneralLedger\", \"TrialBalance\",
   \"ProfitAndLoss\", \"BalanceSheet\", \"TransactionList\".
   params is a map of query parameters, e.g.
   {\"start_date\" \"2026-11-01\" \"end_date\" \"2026-11-30\"}."
  ([report-name]
   (report report-name {}))
  ([report-name params]
   (let [cfg (config/qbo-config)
         token (session/access-token)
         url (str "https://sandbox-quickbooks.api.intuit.com/v3/company/"
                  (:realm-id cfg)
                  "/reports/"
                  report-name)
         resp (http/get url
                        {:query-params params
                         :accept :json
                         :as :json
                         :throw-exceptions? false
                         :oauth-token token})]
     (if (<= 200 (:status resp) 299)
       (:body resp)
       (throw (ex-info "QuickBooks report error"
                       {:report report-name
                        :status (:status resp)
                        :body (:body resp)}))))))

;; == Explore ==
(comment

  ;; Why this exploration:

  ;; - QBO JournalEntry only includes manual entries, not all GL postings
  ;; - Need to find ways to retrieve all posting transaction entities
  ;;   before building the posting-completeness check and
  ;;   journal-level traceability

  ;; Run with: clojure -M:dev
  (require '[fact-contract.qbo.explorer :as qbo]
           '[clojure.pprint :refer [pprint]])

  (def params
    {"start_date" "2026-11-01"
     "end_date" "2026-11-30"})

  ;; ============================================================
  ;; 1. Entity query: Invoice
  ;; ============================================================
  (def invoice-response
    (qbo/query "select * from Invoice maxresults 2"))

  (pprint (select-keys (first (get-in invoice-response
                                      [:QueryResponse :Invoice]))
                       [:Id :DocNumber :TxnDate :TotalAmt :CustomerRef]))
  ;; =>
  {:Id "130",
   :DocNumber "1037",
   :TxnDate "2026-11-25",
   :TotalAmt 362.07,
   :CustomerRef {:value "24", :name "Sonnenschein Family Store"}}

  (pprint (select-keys (first (:Line (first (get-in invoice-response
                                                   [:QueryResponse :Invoice]))))
                       [:Id :Amount :DetailType]))
  ;; =>
  {:Id "1", :Amount 275.0, :DetailType "SalesItemLineDetail"}

  ;; ============================================================
  ;; 2. Report: TrialBalance
  ;; ============================================================
  (def trial-balance (qbo/report "TrialBalance" params))

  (keys trial-balance)
  ;; => (:Header :Columns :Rows)

  (type (get-in trial-balance [:Rows]))
  ;; => clojure.lang.PersistentArrayMap
  ;; Rows shape: {:Row [{:ColData [...]} ...]}

  (pprint (take 2 (get-in trial-balance [:Rows :Row])))
  ;; =>
  ({:ColData
    [{:value "Checking", :id "35"} {:value "2101.00"} {:value ""}]}
   {:ColData
    [{:value "Savings", :id "36"} {:value "800.00"} {:value ""}]})
  ;; KEY: TrialBalance rows have account :id (e.g. "35"), no transaction id.
  ;;      Use TrialBalance as control total, not as drill-down source.

  ;; ============================================================
  ;; 3. Report: GeneralLedger
  ;; ============================================================
  (def general-ledger (qbo/report "GeneralLedger" params))

  ;; Rows shape: {:Row [{:Header {...} :Rows {:Row [...]} :Summary ...} ...]}
  (def gl-sections (get-in general-ledger [:Rows :Row]))
  (def gl-rows (mapcat #(get-in % [:Rows :Row]) gl-sections))

  (pprint (first (filter (fn [row]
                           (some #(= "Invoice" (:value %)) (:ColData row)))
                         gl-rows)))
  ;; =>
  {:ColData
   [{:value "2026-11-03"}
    {:value "Invoice", :id "68"}
    {:value "1022"}
    {:value "Jeff's Jalopies", :id "12"}
    {:value ""}
    {:value "-Split-", :id ""}
    {:value "81.00"}
    {:value "1715.00"}],
   :type "Data"}
  ;; KEY: GeneralLedger transaction row contains transaction type + id:
  ;;      {:value "Invoice", :id "68"}.
  ;;      This is enough to call:
  ;;      (qbo/query "select * from Invoice where Id = '68'")
  ;;      and get the source entity for drill-down.

  (pprint (first (filter (fn [row]
                           (some #(= "Payment" (:value %)) (:ColData row)))
                         gl-rows)))
  ;; =>
  {:ColData
   [{:value "2026-11-02"}
    {:value "Payment", :id "72"}
    {:value ""}
    {:value "Amy's Bird Sanctuary", :id "1"}
    {:value "Amy claims the pest control did not occur"}
    {:value "Accounts Receivable (A/R)", :id "84"}
    {:value "105.00"}
    {:value "4595.76"}],
   :type "Data"}
  ;; KEY: Payment row has {:value "Payment", :id "72"}.
  ;;      Can drill to (qbo/query "select * from Payment where Id = '72'").

  ;; ============================================================
  ;; 4. Report: TransactionList
  ;; ============================================================
  (def transaction-list (qbo/report "TransactionList" params))

  (pprint (first (get-in transaction-list [:Rows :Row])))
  ;; =>
  {:ColData
   [{:value "2026-11-02"}
    {:value "Payment", :id "72"}
    {:value ""}
    {:value "Yes"}
    {:value "Amy's Bird Sanctuary", :id "1"}
    {:value "Amy claims the pest control did not occur"}
    {:value "Checking", :id "35"}
    {:value "Accounts Receivable (A/R)", :id "84"}
    {:value "105.00"}],
   :type "Data"}
  ;; KEY: TransactionList also has transaction type + id; column order differs
  ;;      from GeneralLedger, so inspect Columns before parsing.

  ;; ============================================================
  ;; 5. Other reports (tested)
  ;; ============================================================
  (qbo/report "ProfitAndLoss" params)
  ;; => works; rows omitted here (large)

  (qbo/report "BalanceSheet" params)
  ;; => works; rows omitted here (large)

  ;; ============================================================
  ;; 6. GeneralLedger Columns
  ;; ============================================================
  (pprint (:Columns general-ledger))
  ;; =>
  {:Column
   [{:ColTitle "Date", :ColType "tx_date"}
    {:ColTitle "Transaction Type", :ColType "txn_type"}
    {:ColTitle "Num", :ColType "doc_num"}
    {:ColTitle "Name", :ColType "name"}
    {:ColTitle "Memo/Description", :ColType "memo"}
    {:ColTitle "Split", :ColType "split_acc"}
    {:ColTitle "Amount", :ColType "subt_nat_amount"}
    {:ColTitle "Balance", :ColType "rbal_nat_amount"}]}
  ;; KEY: GeneralLedger column order is fixed:
  ;;   0 Date, 1 Transaction Type (+ id), 2 Num, 3 Name, 4 Memo,
  ;;   5 Split, 6 Amount, 7 Balance.
  ;;   Section Header ColData[0] = account name + id.

  ;; ============================================================
  ;; 7. GeneralLedger distinct transaction types
  ;; ============================================================
  (def gl-row-entries
    (mapcat (fn [section]
              (let [account (first (get-in section [:Header :ColData]))]
                (map (fn [row] {:account account :row row})
                     (get-in section [:Rows :Row]))))
            gl-sections))

  (def gl-txn-types
    (->> gl-row-entries
         (keep (fn [{:keys [row]}]
                 (let [txn (second (:ColData row))]
                   (when (:id txn) (:value txn)))))
         set))

  (sort gl-txn-types)
  ;; =>
  ("Bill"
   "Bill Payment (Check)"
   "Bill Payment (Credit Card)"
   "Cash Expense"
   "Check"
   "Credit Card Expense"
   "Credit Memo"
   "Deposit"
   "Expense"
   "Inventory Adjust"
   "Invoice"
   "Journal Entry"
   "Payment"
   "Refund"
   "Sales Receipt")
  ;; KEY: GeneralLedger gives all posting types in one report; includes
  ;; special rows like Inventory Adjust / Check / Cash Expense.

  ;; ============================================================
  ;; 8. Drill-down: GeneralLedger Journal Entry row -> JournalEntry entity
  ;; ============================================================
  (def je-gl-rows
    (filter (fn [{:keys [row]}]
              (some #(= "Journal Entry" (:value %)) (:ColData row)))
            gl-row-entries))

  (pprint (mapv (fn [{:keys [account row]}]
                  {:account (:value account)
                   :account-id (:id account)
                   :row (:ColData row)})
                (take 2 je-gl-rows)))
  ;; =>
  [{:account "Loan Payable",
    :account-id "43",
    :row
    [{:value "2026-11-22"}
     {:value "Journal Entry", :id "7"}
     {:value ""}
     {:value "", :id ""}
     {:value "Opening Balance"}
     {:value "-Split-", :id ""}
     {:value "4000.00"}
     {:value "4000.00"}]}
   {:account "Opening Balance Equity",
    :account-id "34",
    :row
    [{:value "2026-11-22"}
     {:value "Journal Entry", :id "7"}
     {:value ""}
     {:value "", :id ""}
     {:value "Opening Balance"}
     {:value "-Split-", :id ""}
     {:value "-4000.00"}
     {:value "15095.00"}]}]
  ;; KEY: the same Journal Entry id "7" appears in two account sections;
  ;; each row's account comes from the section Header, not from the Split column.

  (def je-id (some #(when (= "Journal Entry" (:value %)) (:id %))
                   (:ColData (:row (first je-gl-rows)))))

  (def je-entity
    (first (get-in (qbo/query (str "select * from JournalEntry where Id = '" je-id "'"))
                   [:QueryResponse :JournalEntry])))

  (pprint (select-keys je-entity [:Id :TxnDate]))
  ;; => {:Id "7", :TxnDate "2026-11-22"}

  (pprint (:Line je-entity))
  ;; =>
  [{:Id "0",
    :Description "Opening Balance",
    :Amount 4000.0,
    :DetailType "JournalEntryLineDetail",
    :JournalEntryLineDetail
    {:PostingType "Credit", :AccountRef {:value "43", :name "Loan Payable"}},
    :CustomExtensions []}
   {:Id "1",
    :Description "Opening Balance",
    :Amount 4000.0,
    :DetailType "JournalEntryLineDetail",
    :JournalEntryLineDetail
    {:PostingType "Debit",
     :AccountRef {:value "34", :name "Opening Balance Equity"}},
    :CustomExtensions []}]
  ;; KEY: GL row type+id ("Journal Entry" "7") -> JournalEntry entity Id "7";
  ;; entity lines match GL rows (Credit 43 4000 / Debit 34 4000).
  ;; KEY: GL Amount is normal-balance signed per account:
  ;; Loan Payable credit -> +4000; Opening Balance Equity debit -> -4000.

  ;; ============================================================
  ;; 9. Split Invoice: group GL rows by (type, id)
  ;; ============================================================
  (def gl-by-txn
    (->> gl-row-entries
         (filter (fn [{:keys [row]}]
                   (:id (second (:ColData row)))))
         (group-by (fn [{:keys [row]}]
                     (let [txn (second (:ColData row))]
                       [(:value txn) (:id txn)])))))

  (count (get gl-by-txn ["Invoice" "68"]))
  ;; => 3

  (pprint (mapv (fn [{:keys [account row]}]
                  {:account (:value account)
                   :account-id (:id account)
                   :amount (nth (:ColData row) 6)})
                (get gl-by-txn ["Invoice" "68"])))
  ;; =>
  [{:account "Accounts Receivable (A/R)", :account-id "84", :amount "81.00"}
   {:account "Board of Equalization Payable", :account-id "90", :amount "6.00"}
   {:account "Landscaping Services", :account-id "45", :amount "75.00"}]
  ;; KEY: Invoice id "68" has 3 GL rows across 3 account sections;
  ;; AR +81.00 = Tax Payable +6.00 + Revenue +75.00.
  ;; So grouping GL rows by (type, id) + section account reconstructs the posting lines.

  ;; ============================================================
  ;; 10. Key conclusions from this REPL probe
  ;; ============================================================
  ;; 1. QBO JournalEntry entity only contains manual/adjusting entries.
  ;; 2. GeneralLedger report is a promising posting index:
  ;;    one report lists posting transaction types; each Data row has
  ;;    transaction type + id.
  ;; 3. The row's account is the section Header account (name + id).
  ;;    The Split column is a counter-account or "-Split-", not the row account.
  ;; 4. GeneralLedger Amount is natural-balance signed, not absolute:
  ;;    positive = increase in account's normal balance; negative = decrease.
  ;;    Core domain stays: :amount positive + :posting-type :debit/:credit.
  ;;    Adapter must convert using account classification / normal balance
  ;;    (or use source entity PostingType when available).
  ;; 5. Grouping GL rows by (type, id) + section account reconstructs the
  ;;    posting legs. Example Invoice 68:
  ;;      AR +81.00 = Tax Payable +6.00 + Revenue +75.00.
  ;; 6. TrialBalance has account id + balance only: control total, not drill source.
  ;; 7. Drill: GL row type+id -> entity query -> source record.
  ;;    Still need to map GL type strings to QBO entity query names and verify
  ;;    every posting type.
  ;; 8. Completeness check not built yet: compare GL distinct (type, id)
  ;;    against entity queries + TrialBalance; return missing/differences as data.
  ;; 9. Open questions: special rows (Beginning Balance, Inventory Adjust),
  ;;    split rows, all transaction types, sign conversion via classification.
  ;; 10. Never print access tokens or refresh tokens.

  )
