(ns fact-contract.qbo.snapshot
  "Read-only QBO evidence snapshot capture.

  A snapshot records raw QBO responses plus request parameters, tenant and
  captured-at time. It is the evidence anchor for later review versions; it
  does not infer account groupings or write to QBO."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.config :as config]
   [fact-contract.qbo.report :as report]
   [fact-contract.qbo.schema :as qbo-schema]
   [fact-contract.qbo.session :as session]))

;; ==========
;; Snapshot shape

(s/def ::snapshot-id (s/and string? not-empty))
(s/def ::captured-at (s/and string? not-empty))
(s/def ::start-date (s/and string? not-empty))
(s/def ::end-date (s/and string? not-empty))
(s/def ::as-of (s/and string? not-empty))
(s/def ::period
  (s/keys :req-un [::start-date ::end-date ::as-of]))

(s/def ::accounts-query (s/and string? not-empty))
(s/def ::trial-balance-params map?)
(s/def ::general-ledger-params map?)
(s/def ::balance-sheet-params map?)
(s/def ::requests
  (s/keys :req-un [::accounts-query
                   ::trial-balance-params
                   ::general-ledger-params
                   ::balance-sheet-params]))

(s/def ::accounts map?)
(s/def ::trial-balance map?)
(s/def ::general-ledger map?)
(s/def ::balance-sheet map?)
(s/def ::raw
  (s/keys :req-un [::accounts
                   ::trial-balance
                   ::general-ledger
                   ::balance-sheet]))

(s/def ::snapshot
  (s/keys :req-un [::snapshot-id
                   ::domain/accounting-system
                   ::domain/accounting-tenant
                   ::captured-at
                   ::period
                   ::requests
                   ::raw]))

;; ==========
;; Pure assembly and side-effecting capture

(def default-accounts-query
  "select * from Account maxresults 1000")

(defn make-snapshot
  "Assemble a snapshot map from already-fetched raw responses."
  [{:keys [snapshot-id accounting-tenant captured-at
           start-date end-date as-of
           accounts-query
           trial-balance-params general-ledger-params balance-sheet-params
           raw]}]
  {:snapshot-id snapshot-id
   :accounting-system qbo-schema/accounting-system
   :accounting-tenant accounting-tenant
   :captured-at captured-at
   :period {:start-date start-date
            :end-date end-date
            :as-of as-of}
   :requests {:accounts-query (or accounts-query default-accounts-query)
              :trial-balance-params trial-balance-params
              :general-ledger-params general-ledger-params
              :balance-sheet-params balance-sheet-params}
   :raw raw})

(defn fetch-snapshot
  "Fetch raw QBO evidence read-only and return one snapshot map.

  Params are period/report options:
    :snapshot-id, :start-date, :end-date, :as-of
    optional :accounts-query
  QBO credentials come from the existing config/token store."
  [{:keys [snapshot-id start-date end-date as-of accounts-query]}]
  (let [cfg (config/qbo-config)
        report-params {"start_date" start-date
                       "end_date" end-date}
        accounts-query (or accounts-query default-accounts-query)
        raw {:accounts (session/query accounts-query)
             :trial-balance (report/fetch-report "TrialBalance" report-params)
             :general-ledger (report/fetch-report "GeneralLedger" report-params)
             :balance-sheet (report/fetch-report "BalanceSheet" report-params)}]
    (make-snapshot
     {:snapshot-id snapshot-id
      :accounting-tenant (:realm-id cfg)
      :captured-at (str (java.time.Instant/now))
      :start-date start-date
      :end-date end-date
      :as-of as-of
      :accounts-query accounts-query
      :trial-balance-params report-params
      :general-ledger-params report-params
      :balance-sheet-params report-params
      :raw raw})))
