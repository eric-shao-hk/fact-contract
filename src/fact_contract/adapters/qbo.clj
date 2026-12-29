(ns fact-contract.adapters.qbo
  "Pure transformations from raw QBO-shaped snapshot data into core claims.

  This namespace performs no HTTP, token handling, or configuration. It turns
  a raw TrialBalance row into an evidenced account-balance ClaimNode with a
  stable evidence reference. Debit-positive balance is debit - credit."
  (:require
   [clojure.string :as str]
   [fact-contract.adapters.evidence :as evidence]
   [fact-contract.core.claim :as claim]))

(def default-claim-version "qbo-trial-balance-v1")

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- parse-amount
  [value field row]
  (cond
    (number? value) (bigdec value)
    (and (string? value) (not (str/blank? value)))
    (try
      (bigdec (str/trim value))
      (catch NumberFormatException _
        (invalid! (str "Invalid QBO TrialBalance " field)
                  {:field field :value value :row row})))
    :else
    (invalid! (str "Missing QBO TrialBalance " field)
              {:field field :value value :row row})))

(defn debit-positive-balance
  "Compute debit-positive balance from a raw TrialBalance row."
  [row]
  (let [debit (parse-amount (:debit row) "debit" row)
        credit (parse-amount (:credit row) "credit" row)]
    (- debit credit)))

(defn- ensure-string-field!
  [row field]
  (let [v (get row field)]
    (when-not (and (or (string? v) (number? v))
                   (not (str/blank? (str v))))
      (invalid! (str "Missing QBO TrialBalance " field)
                {:field field :row row}))
    (str v)))

(defn trial-balance-account-node
  "Build an evidenced ClaimNode for one QBO TrialBalance account row.

  Context keys:
    :snapshot       raw snapshot with :captured-at and optional :snapshot-id
    :row            raw TrialBalance row
    :scope          core scope map
    :claim-id       claim id string
    :assertion      optional claim assertion (default :recorded-composition)
    :claim-version  optional claim version (default qbo-trial-balance-v1)"
  [{:keys [snapshot row scope claim-id assertion claim-version]
    :or {assertion :recorded-composition}}]
  (when-not (map? row)
    (invalid! "QBO TrialBalance row must be a map" {:row row}))
  (when-not (and (string? claim-id) (not-empty claim-id))
    (invalid! "QBO claim id must be a non-empty string" {:claim-id claim-id}))
  (let [account-id (ensure-string-field! row :account-id)
        account-name (or (not-empty (str (:account-name row "")))
                         account-id)
        balance (debit-positive-balance row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :ledger
              :source-tier :internal
              :record-type :qbo-trial-balance-row
              :record-id account-id
              :record row
              :locator {:account-id account-id}})
        c (claim/claim
           {:id claim-id
            :label (str "QBO TrialBalance account " account-name)
            :value balance
            :owner :fact-contract-system
            :assertion assertion
            :scope scope
            :provenance :qbo-trial-balance
            :version (or claim-version default-claim-version)})]
    (claim/evidenced-node c [ref])))
