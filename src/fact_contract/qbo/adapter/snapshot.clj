(ns fact-contract.qbo.adapter.snapshot
  "Assemble core inputs from one QBO evidence snapshot without inference.

  The snapshot is our captured evidence bundle (raw API responses plus
  captured-at and period); its views can be point-in-time or period-flow.
  Each view is normalized by its own adapter namespace; this namespace only
  coordinates the snapshot-level result."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter.account :as account]
   [fact-contract.qbo.adapter.general-ledger :as general-ledger]
   [fact-contract.qbo.adapter.trial-balance :as trial-balance]
   [fact-contract.qbo.snapshot :as snapshot]))

(defn snapshot->accounts
  "Normalize the snapshot's raw QBO Account master to core accounts, keyed
  by ledger-account-key."
  [snap]
  (when-not (s/valid? ::snapshot/snapshot snap)
    (throw (ex-info "Invalid QBO snapshot"
                    {:type :invalid-snapshot})))
  (let [accounts (account/accounts->domain
                  (get-in snap [:raw :accounts :QueryResponse :Account])
                  (:accounting-tenant snap))]
    (when-not (s/valid? ::domain/accounts accounts)
      (throw (ex-info "Invalid normalized accounts"
                      {:type :invalid-accounts})))
    accounts))

(defn snapshot->entries
  "Normalize the snapshot's GeneralLedger view to domain entries.

  Returns {:entries [...] :exceptions [...]}. Account normal balances come
  from the snapshot's raw Account master, so missing classifications become
  explicit exceptions rather than guessed posting sides."
  [snap]
  (when-not (s/valid? ::snapshot/snapshot snap)
    (throw (ex-info "Invalid QBO snapshot"
                    {:type :invalid-snapshot})))
  (let [raw-accounts (get-in snap [:raw :accounts :QueryResponse :Account])
        normal-balances (account/normal-balances raw-accounts)]
    (general-ledger/general-ledger->entries
     (get-in snap [:raw :general-ledger])
     normal-balances
     (:accounting-system snap)
     (:accounting-tenant snap))))

(defn normalize-snapshot
  "Normalize the Account master, TrialBalance and GeneralLedger views of one
  snapshot.

  Returns the core inputs plus any normalization exceptions. This does not
  infer ledger-account-keys or expected-account-population; those remain
  explicit claims supplied by management or later QBO inference."
  [snap]
  (when-not (s/valid? ::snapshot/snapshot snap)
    (throw (ex-info "Invalid QBO snapshot"
                    {:type :invalid-snapshot})))
  (let [accounts (snapshot->accounts snap)
        trial-balance (trial-balance/trial-balance->reported-account-balances
                       (get-in snap [:raw :trial-balance])
                       (:accounting-system snap)
                       (:accounting-tenant snap))
        entries (snapshot->entries snap)]
    {:accounts accounts
     :reported-account-balances (:reported-account-balances trial-balance)
     :entries (:entries entries)
     :opening-account-balances (:opening-account-balances entries)
     :exceptions (vec (concat (:exceptions trial-balance)
                              (:exceptions entries)))}))
