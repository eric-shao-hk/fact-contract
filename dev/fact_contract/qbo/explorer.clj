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


(comment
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
  ;; Key conclusions from this REPL probe
  ;; ============================================================
  ;; 1. JournalEntry query only returns manual journal entries.
  ;; 2. GeneralLedger report has transaction type + id and can be used to
  ;;    discover Invoice / Payment / Bill / etc. ids for drill-down.
  ;; 3. TrialBalance has account id but no transaction id: control total only.
  ;; 4. To verify completeness: fetch posting entities + compare account
  ;;    totals against TrialBalance / GeneralLedger.
  ;; 5. Never print access tokens or refresh tokens.
  )
