(ns fact-contract.adapters.qbo.report
  "Pure parsers for QBO report responses into raw snapshot shapes accepted by
  the QBO adapters."
  (:require [clojure.string :as str]))

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- amount-text
  [value]
  (if (or (nil? value) (and (string? value) (str/blank? value)))
    "0.00"
    (str value)))

(defn- parse-account-row
  [row]
  (when-not (contains? row :Summary)
    (let [cols (:ColData row)]
      (when-not (and (sequential? cols) (>= (count cols) 3))
        (invalid! "Malformed QBO TrialBalance account row" {:row row}))
      (let [account-id (get-in row [:ColData 0 :id])]
        (when-not (and (string? account-id) (not-empty account-id))
          (invalid! "QBO TrialBalance account row is missing account id"
                    {:row row}))
        {:account-id account-id
         :account-name (or (get-in row [:ColData 0 :value]) "")
         :debit (amount-text (get-in row [:ColData 1 :value]))
         :credit (amount-text (get-in row [:ColData 2 :value]))}))))

(defn trial-balance-rows
  "Extract normalized account rows from a QBO TrialBalance report map,
  skipping summary rows and converting blank money cells to \"0.00\"."
  [report]
  (let [rows (get-in report [:Rows :Row])]
    (when-not (sequential? rows)
      (invalid! "QBO TrialBalance report has no Rows.Row vector"
                {:report-keys (keys report)}))
    (->> rows
         (keep parse-account-row)
         vec)))

(defn trial-balance-snapshot
  "Build the raw snapshot map expected by the QBO TrialBalance adapter.

  Context requires :captured-at and :snapshot-id; :realm-id is carried when
  supplied."
  [report {:keys [captured-at snapshot-id realm-id]}]
  (when-not (and (string? captured-at) (not-empty captured-at))
    (invalid! "TrialBalance snapshot requires :captured-at"
              {:captured-at captured-at}))
  (when-not (and (string? snapshot-id) (not-empty snapshot-id))
    (invalid! "TrialBalance snapshot requires :snapshot-id"
              {:snapshot-id snapshot-id}))
  (cond-> {:snapshot-id snapshot-id
           :captured-at captured-at
           :trial-balance {:rows (trial-balance-rows report)}}
    realm-id (assoc :realm-id realm-id)))
