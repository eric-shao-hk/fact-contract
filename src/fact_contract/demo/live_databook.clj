(ns fact-contract.demo.live-databook
  "Build a read-only data book from live-fetched QBO/Plaid snapshot maps.

  The builder is pure: it receives raw snapshot maps from infra fetchers and
  runs the same adapters and forensic patterns used by the fixture demo. Live
  cash roll-forward inputs are not fetched yet, so proof-of-cash is reported as
  explicitly not built rather than faked."
  (:require
   [fact-contract.adapters.plaid :as plaid]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.forensics.manual-journal-entry :as manual-je]
   [fact-contract.forensics.period-end-invoice-uncollected :as uncollected]
   [fact-contract.forensics.post-period-credit-memo :as credit-memo]))

(defn- claim-summary
  [node]
  (let [c (:claim-node/claim node)
        refs (get-in node [:claim-node/basis :basis/evidence-refs])]
    {:claim/id (:claim/id c)
     :claim/label (:claim/label c)
     :claim/value (:claim/value c)
     :claim/owner (:claim/owner c)
     :claim/assertion (:claim/assertion c)
     :claim/scope (:claim/scope c)
     :claim/evidence (mapv #(select-keys %
                                        [:evidence/source
                                         :evidence/source-tier
                                         :evidence/record-type
                                         :evidence/record-id
                                         :evidence/content-hash])
                           refs)}))

(defn- default-scope
  [period-end]
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Cash"
   :scope/as-of period-end
   :scope/currency :USD})

(defn- trial-balance-claims
  [snapshot scope]
  (let [rows (get-in snapshot [:trial-balance :rows])]
    (mapv (fn [row]
            (qbo/trial-balance-account-node
             {:snapshot snapshot
              :row row
              :scope scope
              :claim-id (str "live-qbo-account-" (:account-id row))
              :assertion :recorded-composition}))
          rows)))

(defn- plaid-account-claims
  [snapshot scope]
  (mapv (fn [row]
          (plaid/account-balance-node
           {:snapshot snapshot
            :row row
            :scope scope
            :claim-id (str "live-plaid-" (:account_id row))
            :assertion :accuracy}))
        (get-in snapshot [:accounts :accounts])))

(defn- snapshot-summary
  [snapshot path]
  {:snapshot-id (:snapshot-id snapshot)
   :captured-at (:captured-at snapshot)
   :rows (count (get-in snapshot path))})

(defn build-live-databook
  "Build a sandbox-live data book from raw snapshots.

  Snapshots:
    :trial-balance / :journal-entries / :invoices / :payments / :credit-memos
    :plaid-accounts / :plaid-transactions

  Options:
    :period-end ISO date (default \"2026-11-30\")
    :scope optional structured scope (default as-of balance-sheet scope)"
  [{:keys [trial-balance journal-entries invoices payments credit-memos
           plaid-accounts plaid-transactions]}
   {:keys [period-end scope]
    :or {period-end "2026-11-30"}}]
  (let [scope (or scope (default-scope period-end))
        je-entries (mapv #(qbo/normalize-journal-entry
                           {:snapshot journal-entries :row %})
                         (:journal-entries journal-entries))
        invoice-rows (mapv #(qbo/normalize-invoice
                             {:snapshot invoices :row %})
                           (:invoices invoices))
        payment-rows (mapv #(qbo/normalize-payment
                             {:snapshot payments :row %})
                           (:payments payments))
        credit-memo-rows (mapv #(qbo/normalize-credit-memo
                                 {:snapshot credit-memos :row %})
                               (:credit-memos credit-memos))
        claims (vec (concat (trial-balance-claims trial-balance scope)
                            (plaid-account-claims plaid-accounts scope)))
        findings (vec (concat
                       (manual-je/period-end-findings
                        je-entries {:period-end period-end})
                       (credit-memo/post-period-credit-memo-findings
                        {:invoices invoice-rows
                         :credit-memos credit-memo-rows}
                        {:period-end period-end})
                       (uncollected/uncollected-findings
                        {:invoices invoice-rows
                         :payments payment-rows}
                        {:period-end period-end})))]
    {:databook/id "sandbox-live-databook"
     :databook/title "Fact Contract Sandbox-Live Data Book"
     :databook/mode :sandbox-live
     :databook/synthetic true
     :databook/period-end period-end
     :databook/counts {:claims (count claims)
                       :findings (count findings)}
     :databook/claims (mapv claim-summary claims)
     :databook/findings findings
     :databook/proof-of-cash
     {:proof-of-cash/status :not-built
      :proof-of-cash/reason :live-cash-roll-forward-inputs-not-fetched}
     :databook/sources
     {:qbo/trial-balance (snapshot-summary trial-balance [:trial-balance :rows])
      :qbo/journal-entries (snapshot-summary journal-entries [:journal-entries])
      :qbo/invoices (snapshot-summary invoices [:invoices])
      :qbo/payments (snapshot-summary payments [:payments])
      :qbo/credit-memos (snapshot-summary credit-memos [:credit-memos])
      :plaid/accounts {:snapshot-id (:snapshot-id plaid-accounts)
                       :captured-at (:captured-at plaid-accounts)
                       :rows (count (get-in plaid-accounts [:accounts :accounts]))}
      :plaid/transactions {:snapshot-id (:snapshot-id plaid-transactions)
                           :captured-at (:captured-at plaid-transactions)
                           :added (count (get-in plaid-transactions [:transactions :added]))}}}))
