(ns fact-contract.infra.qbo.fetch
  "Fetch read-only QBO snapshots using the QBO client and pure report parser."
  (:require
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
