(ns fact-contract.demo.fixture-databook
  "Build a synthetic fixture-backed data book for the first runnable demo.

  The data book uses the same pure adapters, accounting operations, and
  forensic patterns as the rest of the project. It is explicitly synthetic and
  requires no QBO/Plaid login or network access."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [fact-contract.accounting.proof-of-cash :as proof-of-cash]
   [fact-contract.adapters.evidence :as ev]
   [fact-contract.adapters.plaid :as plaid]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]
   [fact-contract.core.figure :as figure]
   [fact-contract.core.review :as review]
   [fact-contract.core.scope :as scope]
   [fact-contract.forensics.manual-journal-entry :as manual-je]
   [fact-contract.forensics.period-end-invoice-uncollected :as uncollected]
   [fact-contract.forensics.post-period-credit-memo :as credit-memo]
   [fact-contract.forensics.revenue-ar-cash :as revenue-ar-cash]))

(defn- load-fixture
  [name]
  (let [resource (io/resource (str "fixtures/" name))]
    (when-not resource
      (throw (ex-info "Missing demo fixture resource"
                      {:resource (str "fixtures/" name)})))
    (-> resource slurp edn/read-string)))

(def as-of-scope
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Cash"
   :scope/as-of "2026-11-30"
   :scope/currency :USD})

(def period-scope
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Cash"
   :scope/from "2026-11-01"
   :scope/to "2026-11-30"
   :scope/currency :USD})

(def demo-snapshot
  {:snapshot-id "demo-synthetic-snapshot-2026-11-30"
   :captured-at "2026-12-30T00:00:00Z"})

(defn- normalize-invoices
  [snapshot]
  (mapv #(qbo/normalize-invoice {:snapshot snapshot :row %})
        (:invoices snapshot)))

(defn- normalize-credit-memos
  [snapshot]
  (mapv #(qbo/normalize-credit-memo {:snapshot snapshot :row %})
        (:credit-memos snapshot)))

(defn- normalize-payments
  [snapshot]
  (mapv #(qbo/normalize-payment {:snapshot snapshot :row %})
        (:payments snapshot)))

(defn- normalize-journal-entries
  [snapshot]
  (mapv #(qbo/normalize-journal-entry {:snapshot snapshot :row %})
        (:journal-entries snapshot)))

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

(def ^:private plaid-claim-ids
  {"plaid-checking-1" "demo-plaid-checking-balance"
   "plaid-savings-1" "demo-plaid-savings-balance"})

(defn- plaid-account-node
  [snapshot row]
  (plaid/account-balance-node
   {:snapshot snapshot
    :row row
    :scope as-of-scope
    :claim-id (get plaid-claim-ids (:account_id row)
                   (str "demo-" (:account_id row) "-balance"))
    :assertion :accuracy}))

(defn- load-account-claims
  []
  (let [tb-snapshot (load-fixture "qbo-trial-balance.edn")
        checking-row (first (filter #(= "35" (:account-id %))
                                    (get-in tb-snapshot [:trial-balance :rows])))
        checking-node (qbo/trial-balance-account-node
                       {:snapshot tb-snapshot
                        :row checking-row
                        :scope as-of-scope
                        :claim-id "demo-qbo-checking-balance"})
        plaid-snapshot (load-fixture "plaid-accounts.edn")
        plaid-nodes (mapv #(plaid-account-node plaid-snapshot %)
                          (get-in plaid-snapshot [:accounts :accounts]))]
    (vec (concat [checking-node] plaid-nodes))))

(defn- demo-bank-accounts
  []
  (let [snapshot (load-fixture "plaid-accounts.edn")
        rows (get-in snapshot [:accounts :accounts])]
    (mapv (fn [row]
            (let [node (plaid-account-node snapshot row)
                  ref (first (get-in node
                                     [:claim-node/basis :basis/evidence-refs]))]
              {:bank-account/id (:account_id row)
               :bank-account/name (:name row)
               :bank-account/current (bigdec (get-in row [:balances :current]))
               :bank-account/available (bigdec (get-in row [:balances :available]))
               :bank-account/evidence-ref
               (select-keys ref [:evidence/source
                                 :evidence/source-tier
                                 :evidence/record-type
                                 :evidence/record-id
                                 :evidence/captured-at
                                 :evidence/content-hash
                                 :evidence/locator])}))
          rows)))

(defn- load-findings
  []
  (let [je-snapshot (load-fixture "qbo-journal-entries.edn")
        je-entries (normalize-journal-entries je-snapshot)
        invoice-snapshot (load-fixture "qbo-invoices.edn")
        invoices (normalize-invoices invoice-snapshot)
        payment-snapshot (load-fixture "qbo-payments.edn")
        payments (normalize-payments payment-snapshot)
        cm-snapshot (load-fixture "qbo-credit-memos.edn")
        credit-memos (normalize-credit-memos cm-snapshot)
        manual-findings (manual-je/period-end-findings
                         je-entries
                         {:period-end "2026-11-30"})
        credit-memo-findings (credit-memo/post-period-credit-memo-findings
                              {:invoices invoices
                               :credit-memos credit-memos}
                              {:period-end "2026-11-30"})
        uncollected-findings (uncollected/uncollected-findings
                              {:invoices invoices
                               :payments payments}
                              {:period-end "2026-11-30"})
        revenue-ar-cash-findings
        (revenue-ar-cash/divergence-findings
         {:invoices [(qbo/normalize-invoice
                      {:snapshot demo-snapshot
                       :row {:Id "demo-sep-invoice"
                             :DocNumber "DEMO-SEP"
                             :TxnDate "2026-09-15"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "1000.00"
                             :Balance "1000.00"}})
                     (qbo/normalize-invoice
                      {:snapshot demo-snapshot
                       :row {:Id "demo-oct-invoice"
                             :DocNumber "DEMO-OCT"
                             :TxnDate "2026-10-15"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "1300.00"
                             :Balance "1300.00"}})
                     (qbo/normalize-invoice
                      {:snapshot demo-snapshot
                       :row {:Id "demo-nov-invoice"
                             :DocNumber "DEMO-NOV"
                             :TxnDate "2026-11-15"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "1500.00"
                             :Balance "1500.00"}})]
          :payments [(qbo/normalize-payment
                      {:snapshot demo-snapshot
                       :row {:Id "demo-sep-payment"
                             :TxnDate "2026-09-20"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "950.00"
                             :UnappliedAmt "0.00"}})
                     (qbo/normalize-payment
                      {:snapshot demo-snapshot
                       :row {:Id "demo-oct-payment"
                             :TxnDate "2026-10-20"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "1000.00"
                             :UnappliedAmt "0.00"}})
                     (qbo/normalize-payment
                      {:snapshot demo-snapshot
                       :row {:Id "demo-nov-payment"
                             :TxnDate "2026-11-20"
                             :CustomerRef {:value "1" :name "Demo Customer"}
                             :TotalAmt "1000.00"
                             :UnappliedAmt "0.00"}})]
          :ar-balances
          (mapv (fn [[period value]]
                  {:ar-balance/period period
                   :ar-balance/value value
                   :ar-balance/evidence-ref
                   (ev/evidence-ref
                    {:snapshot demo-snapshot
                     :source :ledger
                     :source-tier :internal
                     :record-type :demo-ar-balance
                     :record-id (str "ar-" period)
                     :record {:period period :value value}})})
                [["2026-09" 200M]
                 ["2026-10" 500M]
                 ["2026-11" 1000M]])}
         {})]
    (vec (concat manual-findings
                 credit-memo-findings
                 uncollected-findings
                 revenue-ar-cash-findings))))

(defn- demo-cash-node
  [id label value record-id source source-tier]
  (let [ref (ev/evidence-ref
             {:snapshot demo-snapshot
              :source source
              :source-tier source-tier
              :record-type :demo-cash-fact
              :record-id record-id
              :record {:id record-id :label label :value value}})
        c (claim/claim
           {:id id
            :label label
            :value value
            :owner :management
            :assertion :accuracy
            :scope period-scope
            :provenance :demo-fixture
            :version "2026-11"})]
    (claim/evidenced-node c [ref])))

(defn- demo-proof-of-cash
  []
  (let [book {:opening (demo-cash-node "demo-book-opening" "Book opening cash"
                                      1600.00M "book-opening" :ledger :internal)
              :deposits [(demo-cash-node "demo-book-deposit" "Book deposit"
                                         700.00M "book-deposit" :ledger :internal)]
              :withdrawals [(demo-cash-node "demo-book-withdrawal" "Book withdrawal"
                                            300.00M "book-withdrawal" :ledger :internal)]
              :closing (demo-cash-node "demo-book-closing" "Book closing cash"
                                       2000.00M "book-closing" :ledger :internal)}
        bank {:opening (demo-cash-node "demo-bank-opening" "Bank opening cash"
                                      1600.00M "bank-opening" :bank :external)
              :deposits [(demo-cash-node "demo-bank-deposit" "Bank deposit"
                                         700.00M "bank-deposit" :bank :external)]
              :withdrawals [(demo-cash-node "demo-bank-withdrawal"
                                            "Bank withdrawal"
                                            200.00M "bank-withdrawal" :bank :external)]
              :closing (demo-cash-node "demo-bank-closing" "Bank closing cash"
                                       2100.00M "bank-closing" :bank :external)}
        reconciling-items [{:reconciling-item/type :outstanding-check
                            :reconciling-item/effect :add
                            :reconciling-item/claim
                            (demo-cash-node "demo-outstanding-check"
                                            "Outstanding check"
                                            100.00M "outstanding-check-100"
                                            :ledger :internal)}]
        result (proof-of-cash/proof-of-cash
                {:id "demo-poc-2026-11"
                 :scope period-scope
                 :book book
                 :bank bank
                 :reconciling-items reconciling-items})]
    {:proof-of-cash/id (:proof-of-cash/id result)
     :proof-of-cash/outcome (:proof-of-cash/outcome result)
     :proof-of-cash/book-outcome (get-in result [:proof-of-cash/book
                                                 :roll-forward/check-report
                                                 :check-report/outcome])
     :proof-of-cash/bank-outcome (get-in result [:proof-of-cash/bank
                                                 :roll-forward/check-report
                                                 :check-report/outcome])
     :proof-of-cash/bridge-outcome (get-in result [:proof-of-cash/bridge-report
                                                   :check-report/outcome])
     :proof-of-cash/adjustments (mapv (fn [item]
                                       {:reconciling-item/type (:reconciling-item/type item)
                                        :reconciling-item/effect (:reconciling-item/effect item)
                                        :reconciling-item/value (get-in item [:reconciling-item/claim
                                                                              :claim-node/claim
                                                                              :claim/value])})
                                     (:proof-of-cash/reconciling-items result))
     :proof-of-cash/book-closing
     (get-in result [:proof-of-cash/book :roll-forward/closing
                     :claim-node/claim :claim/value])
     :proof-of-cash/bank-closing
     (get-in result [:proof-of-cash/bank :roll-forward/closing
                     :claim-node/claim :claim/value])
     :proof-of-cash/bank-accounts (demo-bank-accounts)
     :proof-of-cash/evidence-version (get-in result [:proof-of-cash/bridge-report
                                                     :check-report/evidence-version])}))



(defn- ledger-posting-node
  [id label value record-id account-id]
  (let [ref (ev/evidence-ref
             {:snapshot demo-snapshot
              :source :ledger
              :source-tier :internal
              :record-type :demo-general-ledger-row
              :record-id record-id
              :record {:id record-id
                       :account-id account-id
                       :amount value
                       :label label
                       :txn-date "2026-11-30"}})
        c (claim/claim
           {:id id
            :label label
            :value value
            :owner :management
            :assertion :recorded-composition
            :scope as-of-scope
            :provenance :demo-fixture
            :version "2026-11"})]
    (claim/evidenced-node c [ref])))

(defn- composed-claim-node
  [id label value children]
  (claim/composed-node
   (claim/claim
    {:id id
     :label label
     :value value
     :owner :management
     :assertion :recorded-composition
     :scope as-of-scope
     :provenance :demo-rollup
     :version "2026-11"})
   (claim/rule {:id :composition/sum :version "rule-v1"})
   children))

(defn- demo-cash-drill-node
  []
  (let [checking-postings
        [(ledger-posting-node "demo-gl-checking-opening" "Checking opening"
                              1000.00M "gl-checking-opening-1" "35")
         (ledger-posting-node "demo-gl-checking-deposit" "Checking deposit"
                              500.00M "gl-checking-deposit-1" "35")
         (ledger-posting-node "demo-gl-checking-withdrawal" "Checking withdrawal"
                              -300.00M "gl-checking-withdrawal-1" "35")]
        savings-postings
        [(ledger-posting-node "demo-gl-savings-opening" "Savings opening"
                              600.00M "gl-savings-opening-1" "36")
         (ledger-posting-node "demo-gl-savings-deposit" "Savings deposit"
                              200.00M "gl-savings-deposit-1" "36")]
        checking-node (composed-claim-node "demo-drill-checking" "Checking"
                                            1200.00M checking-postings)
        savings-node (composed-claim-node "demo-drill-savings" "Savings"
                                           800.00M savings-postings)]
    (composed-claim-node "demo-drill-cash" "Cash" 2000.00M
                         [checking-node savings-node])))

(defn- evidence-summary
  [ref]
  (select-keys ref [:evidence/source
                    :evidence/source-tier
                    :evidence/record-type
                    :evidence/record-id
                    :evidence/captured-at
                    :evidence/content-hash]))

(defn- drill-node-summary
  [node]
  (let [claim (:claim-node/claim node)
        basis (:claim-node/basis node)
        kind (:basis/kind basis)
        rule (:basis/rule basis)
        children (case kind
                   :composed (mapv drill-node-summary (:basis/children basis))
                   :compared [(drill-node-summary (:basis/left basis))
                              (drill-node-summary (:basis/right basis))]
                   [])
        evidence-refs (case kind
                        :evidenced (mapv evidence-summary
                                         (:basis/evidence-refs basis))
                        :exception (mapv evidence-summary
                                         (get-in basis [:basis/finding
                                                        :finding/evidence-refs]
                                                 []))
                        [])]
    {:drill/claim-id (:claim/id claim)
     :drill/label (:claim/label claim)
     :drill/value (:claim/value claim)
     :drill/assertion (:claim/assertion claim)
     :drill/owner (:claim/owner claim)
     :drill/scope (:claim/scope claim)
     :drill/basis-kind kind
     :drill/rule (when rule
                   {:rule/id (:rule/id rule)
                    :rule/version (:rule/version rule)})
     :drill/status (drill/status node)
     :drill/evidence-refs evidence-refs
     :drill/children children}))

(def revenue-scope
  {:scope/entity "sandbox"
   :scope/statement :income-statement
   :scope/figure "Revenue"
   :scope/from "2026-11-01"
   :scope/to "2026-11-30"
   :scope/currency :USD})

(def ^:private revenue-invoice-rows
  [{:id "demo-invoice-1001"
    :label "Invoice INV-1001 — Acme"
    :amount 3200.00M
    :evidenced? true}
   {:id "demo-invoice-1002"
    :label "Invoice INV-1002 — Beta"
    :amount 1800.00M
    :evidenced? true}
   {:id "demo-invoice-1003"
    :label "Invoice INV-1003 — cut-off support"
    :amount 900.00M
    :evidenced? false}])

(defn- revenue-evidence-ref
  [invoice-id amount]
  (ev/evidence-ref
   {:snapshot demo-snapshot
    :source :ledger
    :source-tier :internal
    :record-type :qbo-invoice
    :record-id invoice-id
    :record {:id invoice-id :amount amount}}))

(defn- revenue-invoice-node
  [{:keys [id label amount evidenced?]}]
  (let [claim (claim/claim
               {:id id
                :label label
                :value (when evidenced? amount)
                :owner :management
                :assertion :occurrence
                :scope revenue-scope
                :provenance :demo-fixture
                :version "2026-11"})]
    (if evidenced?
      (claim/evidenced-node claim [(revenue-evidence-ref id amount)])
      (claim/unknown-node claim :no-provenance))))

(defn- demo-revenue-drill-node
  []
  (let [rows revenue-invoice-rows
        root-claim (claim/claim
                    {:id "demo-revenue-rollup"
                     :label "Revenue — cut-off support"
                     :value (reduce + 0M (map :amount rows))
                     :owner :management
                     :assertion :recorded-composition
                     :scope revenue-scope
                     :provenance :demo-rollup
                     :version "2026-11"})]
    (claim/composed-node
     root-claim
     (claim/rule {:id :composition/sum :version "rule-v1"})
     (mapv revenue-invoice-node rows))))

(defn- tree-summary
  [tree-id figure-id title root]
  (let [report (check/check-tree root)]
    {:drill/tree-id tree-id
     :drill/figure-id figure-id
     :drill/title title
     :drill/root (drill-node-summary root)
     :drill/check-report {:check-report/outcome (:check-report/outcome report)
                          :check-report/result-count
                          (count (:check-report/results report))}}))

(defn- demo-drill-trees
  []
  [(tree-summary "demo-cash-rollup"
                 "demo-cash-stated"
                 "Cash → Accounts → GL postings → Evidence"
                 (demo-cash-drill-node))
   (tree-summary "demo-revenue-rollup"
                 "demo-revenue-refused"
                 "Revenue → Invoices → Source evidence"
                 (demo-revenue-drill-node))])

(defn- evidenced-leaf-nodes
  [node]
  (let [basis (:claim-node/basis node)]
    (case (:basis/kind basis)
      :evidenced [node]
      :composed (mapcat evidenced-leaf-nodes (:basis/children basis))
      :compared (mapcat evidenced-leaf-nodes [(:basis/left basis)
                                              (:basis/right basis)])
      [])))

(defn- node->figure-entry
  [node]
  (let [claim (:claim-node/claim node)
        ref (first (get-in node [:claim-node/basis :basis/evidence-refs]))]
    {:entry/id (:claim/id claim)
     :entry/amount (:claim/value claim)
     :entry/evidence-ref ref}))

(defn- revenue-figure-entry
  [{:keys [id amount evidenced?]}]
  (cond-> {:entry/id id
           :entry/amount amount}
    evidenced?
    (assoc :entry/evidence-ref (revenue-evidence-ref id amount))))

(defn- demo-figures
  []
  (let [refused-revenue
        (figure/figure
         {:figure/id "demo-revenue-refused"
          :figure/label "Revenue — cut-off support"
          :figure/scope revenue-scope
          :figure/contributions
          (mapv revenue-figure-entry revenue-invoice-rows)})
        stated-cash
        (figure/figure
         {:figure/id "demo-cash-stated"
          :figure/label "Cash"
          :figure/scope as-of-scope
          :figure/contributions
          (mapv node->figure-entry
                (evidenced-leaf-nodes (demo-cash-drill-node)))})]
    [refused-revenue stated-cash]))

(defn- demo-cutoff-warnings
  []
  [{:cutoff-warning/id "cutoff-demo-revenue-invoice-1003"
    :cutoff-warning/figure-id "demo-revenue-refused"
    :cutoff-warning/entry-id "demo-invoice-1003"
    :cutoff-warning/assertion :cut-off
    :cutoff-warning/status :missing-support
    :cutoff-warning/scope revenue-scope
    :cutoff-warning/message
    "INV-1003 has no delivery, acceptance, or service-completion evidence for the 2026-11-30 cut-off."
    :cutoff-warning/question
    "What evidence shows INV-1003 was earned before 2026-11-30?"}])

(defn- demo-reviews
  [claims]
  (if-let [node (first (filter #(= "demo-qbo-checking-balance"
                                   (get-in % [:claim-node/claim :claim/id]))
                               claims))]
    (let [claim (:claim-node/claim node)
          base {:target-claim-id (:claim/id claim)
                :reviewer "demo-advisor"
                :conclusion :no-exception
                :reviewed-evidence-hashes (drill/evidence-hashes node)
                :reviewed-at "2026-12-30T00:00:00Z"}
          current-review (review/review
                          (assoc base
                                 :id "demo-review-qbo-checking-current"
                                 :target-claim-version (:claim/version claim)))
          stale-review (review/review
                        (assoc base
                               :id "demo-review-qbo-checking-stale"
                               :target-claim-version "2026-10"))
          summarize (fn [r]
                      {:review/id (:review/id r)
                       :review/target-claim-id (:review/target-claim-id r)
                       :review/target-claim-version (:review/target-claim-version r)
                       :review/reviewer (:review/reviewer r)
                       :review/conclusion (:review/conclusion r)
                       :review/reviewed-at (:review/reviewed-at r)
                       :review/status (review/review-status r node)})]
      [(summarize current-review) (summarize stale-review)])
    []))

(defn fixture-databook
  "Build the synthetic fixture data book used by the demo runtime."
  []
  (let [claims (load-account-claims)
        findings (load-findings)
        poc (demo-proof-of-cash)
        reviews (demo-reviews claims)
        drill-trees (demo-drill-trees)
        figures (demo-figures)
        review-statuses (frequencies (map :review/status reviews))]
    {:databook/id "fixture-databook"
     :databook/title "Fact Contract Fixture Data Book"
     :databook/mode :fixture
     :databook/synthetic true
     :databook/counts {:claims (count claims)
                       :findings (count findings)
                       :reviews (count reviews)
                       :figures (count figures)
                       :refused-figures (count (filter figure/refused? figures))}
     :databook/claims (mapv claim-summary claims)
     :databook/figures figures
     :databook/cutoff-warnings (demo-cutoff-warnings)
     :databook/drill-trees drill-trees
     :databook/findings findings
     :databook/reviews reviews
     :databook/review-summary {:current (get review-statuses :current 0)
                               :stale (get review-statuses :stale 0)
                               :target-mismatch (get review-statuses :target-mismatch 0)}
     :databook/proof-of-cash poc}))
