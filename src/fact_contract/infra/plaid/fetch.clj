(ns fact-contract.infra.plaid.fetch
  "Fetch read-only Plaid Sandbox snapshots for accounts and transactions."
  (:require
   [fact-contract.infra.plaid.client :as client]
   [fact-contract.infra.plaid.token-store :as token-store])
  (:import (java.time Instant)))

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- require-string!
  [value field]
  (when-not (and (string? value) (not-empty value))
    (invalid! (str "Missing " field) {field value}))
  value)

(defn fetch-accounts-snapshot
  "Fetch a Plaid accounts/get snapshot using the stored access token.

  Options:
    :config-path  Plaid config EDN path (required)
    :token-path   Plaid token EDN path (required)
    :captured-at  optional ISO instant string (defaults to now)
    :snapshot-id  optional snapshot id (defaults plaid-accounts-<item-id>)"
  [{:keys [config-path token-path captured-at snapshot-id]}]
  (require-string! config-path :config-path)
  (require-string! token-path :token-path)
  (let [config (client/load-config config-path)
        token (token-store/read-token token-path)
        response (client/get-accounts config (:access-token token))
        captured (or captured-at (str (Instant/now)))]
    {:snapshot-id (or snapshot-id (str "plaid-accounts-" (:item-id token)))
     :captured-at captured
     :item-id (:item-id token)
     :accounts {:accounts (:accounts response)
                :item (:item response)}}))

(defn fetch-transactions-snapshot
  "Fetch one Plaid transactions/sync page using the stored access token.

  Options:
    :config-path  Plaid config EDN path (required)
    :token-path   Plaid token EDN path (required)
    :cursor       optional Plaid sync cursor
    :captured-at  optional ISO instant string (defaults to now)
    :snapshot-id  optional snapshot id (defaults plaid-transactions-<item-id>)"
  [{:keys [config-path token-path cursor captured-at snapshot-id]}]
  (require-string! config-path :config-path)
  (require-string! token-path :token-path)
  (let [config (client/load-config config-path)
        token (token-store/read-token token-path)
        response (client/sync-transactions config (:access-token token) cursor)
        captured (or captured-at (str (Instant/now)))]
    {:snapshot-id (or snapshot-id (str "plaid-transactions-" (:item-id token)))
     :captured-at captured
     :item-id (:item-id token)
     :transactions {:added (:added response)
                    :modified (:modified response)
                    :removed (:removed response)
                    :next-cursor (:next_cursor response)
                    :has-more (:has_more response)}}))
