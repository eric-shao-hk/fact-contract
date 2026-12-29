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

(defn- parse-amount
  [value balance-kind row]
  (cond
    (number? value) (bigdec value)
    (and (string? value) (not (str/blank? value)))
    (try
      (bigdec (str/trim value))
      (catch NumberFormatException _
        (invalid! (str "Invalid Plaid " (name balance-kind) " balance")
                  {:balance-kind balance-kind :value value :row row})))
    :else
    (invalid! (str "Missing Plaid " (name balance-kind) " balance")
              {:balance-kind balance-kind :value value :row row})))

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
