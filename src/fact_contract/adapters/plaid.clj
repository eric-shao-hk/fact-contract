(ns fact-contract.adapters.plaid
  "Pure transformations from raw Plaid-shaped snapshot data into core claims.

  This namespace performs no HTTP, Link flow, token storage, or configuration.
  It turns a raw Plaid account row into an evidenced bank-balance ClaimNode
  with a stable external evidence reference."
  (:require
   [clojure.string :as str]
   [fact-contract.adapters.evidence :as evidence]
   [fact-contract.core.claim :as claim]))

(def default-claim-version "plaid-account-balance-v1")
(def valid-balance-kinds #{:current :available})

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- parse-number
  [value field row]
  (cond
    (number? value) (bigdec value)
    (and (string? value) (not (str/blank? value)))
    (try
      (bigdec (str/trim value))
      (catch NumberFormatException _
        (invalid! (str "Invalid Plaid " field)
                  {:field field :value value :row row})))
    :else
    (invalid! (str "Missing Plaid " field)
              {:field field :value value :row row})))

(defn- parse-amount
  [value balance-kind row]
  (parse-number value (str (name balance-kind) " balance") row))

(defn- ensure-account-id!
  [row]
  (let [v (:account_id row)]
    (when-not (and (or (string? v) (number? v))
                   (not (str/blank? (str v))))
      (invalid! "Missing Plaid account_id" {:row row}))
    (str v)))

(defn account-balance-node
  "Build an evidenced ClaimNode for one Plaid account balance.

  Context keys:
    :snapshot       raw snapshot with :captured-at and optional :snapshot-id
    :row            raw Plaid account map
    :scope          core scope map
    :claim-id       claim id string
    :balance-kind   :current (default) or :available
    :assertion      optional claim assertion (default :accuracy)
    :claim-version  optional claim version (default plaid-account-balance-v1)"
  [{:keys [snapshot row scope claim-id balance-kind assertion claim-version]
    :or {balance-kind :current
         assertion :accuracy}}]
  (when-not (map? row)
    (invalid! "Plaid account row must be a map" {:row row}))
  (when-not (contains? valid-balance-kinds balance-kind)
    (invalid! "Plaid balance-kind must be :current or :available"
              {:balance-kind balance-kind}))
  (when-not (and (string? claim-id) (not-empty claim-id))
    (invalid! "Plaid claim id must be a non-empty string" {:claim-id claim-id}))
  (let [account-id (ensure-account-id! row)
        account-name (or (not-empty (str (:name row ""))) account-id)
        mask (:mask row)
        raw-balance (get-in row [:balances balance-kind])
        balance (parse-amount raw-balance balance-kind row)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :bank
              :source-tier :external
              :record-type :plaid-account
              :record-id account-id
              :record row
              :locator (cond-> {:account-id account-id
                                :balance-kind balance-kind}
                         (not-empty (str mask "")) (assoc :mask (str mask)))})
        c (claim/claim
           {:id claim-id
            :label (str "Plaid account balance " account-name)
            :value balance
            :owner :fact-contract-system
            :assertion assertion
            :scope scope
            :provenance :plaid-account-balance
            :version (or claim-version default-claim-version)})]
    (claim/evidenced-node c [ref])))

(defn- ensure-string-field!
  [row field]
  (let [v (get row field)]
    (when-not (and (or (string? v) (number? v))
                   (not (str/blank? (str v))))
      (invalid! (str "Missing Plaid " field) {:field field :row row}))
    (str v)))

(defn normalize-transaction
  "Normalize one raw Plaid transaction row into a plain transaction record
  with an external EvidenceRef. Plaid keeps its raw amount sign (positive =
  money leaving the account); :plaid-transaction/flow exposes an explicit
  :outflow / :inflow / :zero direction."
  [{:keys [snapshot row]}]
  (when-not (map? row)
    (invalid! "Plaid transaction row must be a map" {:row row}))
  (let [transaction-id (ensure-string-field! row :transaction_id)
        account-id (ensure-string-field! row :account_id)
        date (ensure-string-field! row :date)
        raw-amount (parse-number (:amount row) "transaction amount" row)
        pending (if (contains? row :pending)
                  (:pending row)
                  false)
        _ (when-not (boolean? pending)
            (invalid! "Plaid pending flag must be boolean" {:pending pending :row row}))
        flow (cond
               (pos? raw-amount) :outflow
               (neg? raw-amount) :inflow
               :else :zero)
        ref (evidence/evidence-ref
             {:snapshot snapshot
              :source :bank
              :source-tier :external
              :record-type :plaid-transaction
              :record-id transaction-id
              :record row
              :locator {:transaction-id transaction-id
                        :account-id account-id}})]
    {:plaid-transaction/id transaction-id
     :plaid-transaction/account-id account-id
     :plaid-transaction/date date
     :plaid-transaction/authorized-date (:authorized_date row)
     :plaid-transaction/name (or (not-empty (str (:name row "")))
                                 (not-empty (str (:merchant_name row "")))
                                 "")
     :plaid-transaction/merchant-name (:merchant_name row)
     :plaid-transaction/amount raw-amount
     :plaid-transaction/flow flow
     :plaid-transaction/pending pending
     :plaid-transaction/currency (:iso_currency_code row)
     :plaid-transaction/evidence-ref ref}))

