(ns fact-contract.infra.qbo.fetch
  "Fetch read-only QBO snapshots using the QBO client and pure report parser."
  (:require
   [clojure.string :as str]
   [fact-contract.adapters.qbo.report :as report]
   [fact-contract.infra.qbo.client :as client])
  (:import (java.time Instant)))

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- require-string!
  [value field]
  (when-not (and (string? value) (not-empty value))
    (invalid! (str "Missing " field) {field value}))
  value)

(defn fetch-trial-balance-snapshot
  "Refresh the QBO token, fetch a TrialBalance report, and return the raw
  snapshot shape accepted by the adapter.

  Options:
    :config-path  QBO config EDN path (required)
    :token-path   QBO token EDN path (required)
    :start-date   ISO date (required)
    :end-date     ISO date (required)
    :captured-at  optional ISO instant string (defaults to now)
    :snapshot-id  optional snapshot id (defaults qbo-trial-balance-<end-date>)"
  [{:keys [config-path token-path start-date end-date captured-at snapshot-id]}]
  (require-string! config-path :config-path)
  (require-string! token-path :token-path)
  (require-string! start-date :start-date)
  (require-string! end-date :end-date)
  (let [config (client/load-config config-path)
        token-meta (client/refresh-access-token! config token-path)
        access-token (:access-token token-meta)
        report (client/get-json config
                                access-token
                                "/reports/TrialBalance"
                                {:start_date start-date
                                 :end_date end-date})
        captured (or captured-at (str (Instant/now)))
        snapshot-id (or snapshot-id (str "qbo-trial-balance-" end-date))]
    (report/trial-balance-snapshot report
                                   {:captured-at captured
                                    :snapshot-id snapshot-id
                                    :realm-id (:realm-id config)})))

(def entity-snapshot-keys
  {"JournalEntry" :journal-entries
   "Invoice" :invoices
   "Payment" :payments
   "CreditMemo" :credit-memos})

(def entity-slugs
  {"JournalEntry" "journal-entry"
   "Invoice" "invoice"
   "Payment" "payment"
   "CreditMemo" "credit-memo"})

(defn- query-text
  [entity max-results]
  (str "select * from " entity " MAXRESULTS " max-results))

(defn query-rows
  "Extract normalized rows from a QBO query response for one entity name."
  [response entity]
  (when-not (contains? entity-snapshot-keys entity)
    (invalid! "Unsupported QBO query entity" {:entity entity}))
  (let [rows (get-in response [:QueryResponse (keyword entity)])]
    (cond
      (nil? rows) []
      (sequential? rows) (vec rows)
      (map? rows) [rows]
      :else (invalid! "Unexpected QBO query rows shape"
                      {:entity entity :rows rows}))))

(defn fetch-entity-snapshot
  "Refresh the QBO token, query one accounting entity, and return a raw
  snapshot map matching the fixture shape.

  Options:
    :config-path  QBO config EDN path (required)
    :token-path   QBO token EDN path (required)
    :entity       JournalEntry / Invoice / Payment / CreditMemo (required)
    :max-results  default 1000, must be 1..1000
    :captured-at  optional ISO instant string (defaults to now)
    :snapshot-id  optional snapshot id"
  [{:keys [config-path token-path entity max-results captured-at snapshot-id]}]
  (require-string! config-path :config-path)
  (require-string! token-path :token-path)
  (require-string! entity :entity)
  (when-not (contains? entity-snapshot-keys entity)
    (invalid! "Unsupported QBO query entity" {:entity entity}))
  (let [max-results (or max-results 1000)]
    (when-not (and (int? max-results) (<= 1 max-results 1000))
      (invalid! ":max-results must be an integer between 1 and 1000"
                {:max-results max-results}))
    (let [config (client/load-config config-path)
          token-meta (client/refresh-access-token! config token-path)
          access-token (:access-token token-meta)
          response (client/get-json config
                                    access-token
                                    "/query"
                                    {:query (query-text entity max-results)})
          rows (query-rows response entity)
          captured (or captured-at (str (Instant/now)))
          snapshot-id (or snapshot-id
                          (str "qbo-" (get entity-slugs entity) "-snapshot"))]
      {:snapshot-id snapshot-id
       :captured-at captured
       :realm-id (:realm-id config)
       (get entity-snapshot-keys entity) rows})))

