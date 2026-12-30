(ns fact-contract.forensics.pattern-matrix-test
  "True-positive and false-positive fixture matrix for the four forensic
  patterns.

  Each case names why it should fire or why it is excluded. The matrix is a
  regression contract for thresholds and boundaries, not a claim that the
  heuristics measure real-world precision or recall."
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.forensics.manual-journal-entry :as manual-je]
   [fact-contract.forensics.period-end-invoice-uncollected :as uncollected]
   [fact-contract.forensics.post-period-credit-memo :as credit-memo]
   [fact-contract.forensics.revenue-ar-cash :as rev-ar-cash]))

(defn- ev
  [id]
  (fx/ev-ref "ledger" id))

(defn- journal-entry
  [id date amount]
  {:journal-entry/id id
   :journal-entry/txn-date date
   :journal-entry/total-debit amount
   :journal-entry/evidence-ref (ev id)})

(defn- invoice
  [id date total balance]
  {:invoice/id id
   :invoice/txn-date date
   :invoice/total total
   :invoice/balance balance
   :invoice/evidence-ref (ev id)})

(defn- linked-txns
  [invoice-ids]
  (mapv (fn [invoice-id]
          {:linked-txn/type :invoice
           :linked-txn/id invoice-id})
        invoice-ids))

(defn- credit-memo
  [id date total invoice-ids]
  {:credit-memo/id id
   :credit-memo/txn-date date
   :credit-memo/total total
   :credit-memo/linked-txns (linked-txns invoice-ids)
   :credit-memo/evidence-ref (ev id)})

(defn- payment
  [id date total invoice-ids]
  {:payment/id id
   :payment/txn-date date
   :payment/total total
   :payment/linked-txns (linked-txns invoice-ids)
   :payment/evidence-ref (ev id)})

(defn- ar-balance
  [period value]
  {:ar-balance/period period
   :ar-balance/value value
   :ar-balance/evidence-ref (ev (str "ar-" period))})

(defn- assert-matrix
  [pattern-label finding-type run-case cases]
  (doseq [{:keys [case expected why] :as matrix-case} cases]
    (testing (str pattern-label " / " (name case) " — " why)
      (let [findings (run-case matrix-case)]
        (if expected
          (do
            (is (= 1 (count findings)))
            (when-let [finding (first findings)]
              (is (= finding-type (:finding/type finding)))
              (is (seq (:finding/evidence-refs finding)))))
          (is (empty? findings)))))))

;; ---------------------------------------------------------------------------
;; Manual journal entry matrix
;; ---------------------------------------------------------------------------

(defn- run-manual-je
  [{:keys [entry options]}]
  (manual-je/period-end-findings
   [entry]
   (merge {:period-end "2026-11-30"} options)))

(def manual-je-matrix
  [{:case :tp-period-end-round-je
    :entry (journal-entry "je-tp" "2026-11-28" 5000M)
    :expected true
    :why "round 5000 two days before period end is inside the default 3-day window"}
   {:case :tp-period-end-date-included
    :entry (journal-entry "je-tp-boundary" "2026-11-30" 1000M)
    :expected true
    :why "entry on period end has days-before 0 and is included"}
   {:case :fp-non-round-amount
    :entry (journal-entry "je-fp-fraction" "2026-11-28" 4321.50M)
    :expected false
    :why "4321.50 is not a multiple of the default round unit 1000"}
   {:case :fp-outside-window
    :entry (journal-entry "je-fp-old" "2026-11-26" 5000M)
    :expected false
    :why "four days before period end is outside the default window-days 3"}
   {:case :fp-after-period-end
    :entry (journal-entry "je-fp-after" "2026-12-01" 5000M)
    :expected false
    :why "post-period entry has negative days-before and is excluded"}
   {:case :fp-below-min-amount
    :entry (journal-entry "je-fp-small" "2026-11-28" 500M)
    :options {:min-amount 1000M}
    :expected false
    :why "amount is below the configured min-amount threshold"}
   {:case :fp-non-positive-amount
    :entry (journal-entry "je-fp-zero" "2026-11-28" 0M)
    :expected false
    :why "round-amount requires a positive total debit"}])

;; ---------------------------------------------------------------------------
;; Post-period credit memo matrix
;; ---------------------------------------------------------------------------

(def credit-memo-invoices
  [(invoice "inv-pe" "2026-11-27" 5000M 5000M)
   (invoice "inv-old" "2026-11-10" 5000M 5000M)])

(defn- run-credit-memo
  [{:keys [memos options]}]
  (credit-memo/post-period-credit-memo-findings
   {:invoices credit-memo-invoices
    :credit-memos memos}
   (merge {:period-end "2026-11-30"} options)))

(def credit-memo-matrix
  [{:case :tp-post-period-credit-memo
    :memos [(credit-memo "cm-tp" "2026-12-03" 500M ["inv-pe"])]
    :expected true
    :why "positive credit memo three days after period end links to a period-end invoice"}
   {:case :tp-first-post-period-day
    :memos [(credit-memo "cm-tp-day1" "2026-12-01" 500M ["inv-pe"])]
    :expected true
    :why "credit memo one day after period end is the first allowed lookahead day"}
   {:case :fp-linked-invoice-outside-window
    :memos [(credit-memo "cm-fp-old-invoice" "2026-12-03" 500M ["inv-old"])]
    :expected false
    :why "linked invoice is twenty days before period end, outside invoice-window-days 7"}
   {:case :fp-unlinked-credit-memo
    :memos [(credit-memo "cm-fp-unlinked" "2026-12-03" 500M [])]
    :expected false
    :why "credit memo has no link to any period-end invoice"}
   {:case :fp-credit-memo-on-period-end
    :memos [(credit-memo "cm-fp-period-end" "2026-11-30" 500M ["inv-pe"])]
    :expected false
    :why "days-after must be at least 1; a credit memo on period end is not post-period"}
   {:case :fp-credit-memo-beyond-lookahead
    :memos [(credit-memo "cm-fp-late" "2027-01-01" 500M ["inv-pe"])]
    :expected false
    :why "thirty-two days after period end exceeds the default lookahead-days 30"}
   {:case :fp-below-min-amount
    :memos [(credit-memo "cm-fp-small" "2026-12-03" 500M ["inv-pe"])]
    :options {:min-amount 1000M}
    :expected false
    :why "credit memo total is below the configured min-amount"}
   {:case :fp-non-positive-credit-memo
    :memos [(credit-memo "cm-fp-zero" "2026-12-03" 0M ["inv-pe"])]
    :expected false
    :why "zero-total credit memo is not a positive revenue reversal amount"}])

;; ---------------------------------------------------------------------------
;; Period-end invoice uncollected matrix
;; ---------------------------------------------------------------------------

(defn- run-uncollected
  [{:keys [invoices payments options]}]
  (uncollected/uncollected-findings
   {:invoices invoices
    :payments payments}
   (merge {:period-end "2026-11-30"} options)))

(def uncollected-matrix
  [{:case :tp-uncollected-period-end-invoice
    :invoices [(invoice "inv-tp" "2026-11-27" 5000M 5000M)]
    :payments []
    :expected true
    :why "period-end invoice has open balance and no linked post-period payment"}
   {:case :tp-period-end-date-included
    :invoices [(invoice "inv-tp-boundary" "2026-11-30" 5000M 5000M)]
    :payments []
    :expected true
    :why "invoice dated on period end has days-before 0 and is included"}
   {:case :fp-settled-by-post-period-payment
    :invoices [(invoice "inv-fp-paid" "2026-11-27" 5000M 5000M)]
    :payments [(payment "pay-fp" "2026-12-05" 5000M ["inv-fp-paid"])]
    :expected false
    :why "linked payment within 30 days after period end settles the invoice"}
   {:case :fp-invoice-outside-window
    :invoices [(invoice "inv-fp-old" "2026-11-10" 5000M 5000M)]
    :payments []
    :expected false
    :why "invoice twenty days before period end is outside invoice-window-days 7"}
   {:case :fp-zero-open-balance
    :invoices [(invoice "inv-fp-zero" "2026-11-27" 5000M 0M)]
    :payments []
    :expected false
    :why "invoice with zero open balance is already settled"}
   {:case :fp-below-min-open-balance
    :invoices [(invoice "inv-fp-small" "2026-11-27" 500M 500M)]
    :payments []
    :options {:min-open-balance 1000M}
    :expected false
    :why "open balance is below the configured min-open-balance"}])

;; ---------------------------------------------------------------------------
;; Revenue / AR / cash divergence matrix
;; ---------------------------------------------------------------------------

(defn- period-data
  [periods]
  (let [invoices (mapv (fn [[period {:keys [revenue]}]]
                         (invoice (str "inv-" period)
                                  (str period "-15")
                                  revenue
                                  revenue))
                       periods)
        payments (mapv (fn [[period {:keys [cash]}]]
                         (payment (str "pay-" period)
                                  (str period "-20")
                                  cash
                                  []))
                       periods)
        ar-balances (mapv (fn [[period {:keys [ar]}]]
                            (ar-balance period ar))
                          periods)]
    {:invoices invoices
     :payments payments
     :ar-balances ar-balances}))

(defn- run-rev-ar
  [{:keys [periods options]}]
  (rev-ar-cash/divergence-findings
   (period-data periods)
   (or options {})))

(def rev-ar-matrix
  [{:case :tp-revenue-ar-cash-divergence
    :periods [["2026-09" {:revenue 1000M :cash 950M :ar 200M}]
              ["2026-10" {:revenue 1300M :cash 1000M :ar 500M}]]
    :expected true
    :why "revenue grows 30%, AR grows 150% (gap 120pp), collection ratio falls 95% to 76.9%"}
   {:case :fp-healthy-growth-and-collection
    :periods [["2026-09" {:revenue 1000M :cash 950M :ar 200M}]
              ["2026-10" {:revenue 1200M :cash 1150M :ar 210M}]]
    :expected false
    :why "AR grows slower than revenue and collection ratio improves"}
   {:case :fp-collection-drop-but-ar-gap-too-small
    :periods [["2026-09" {:revenue 1000M :cash 950M :ar 200M}]
              ["2026-10" {:revenue 1100M :cash 920M :ar 210M}]]
    :expected false
    :why "collection ratio falls 95% to 83.6%, but AR growth does not exceed revenue growth by 10pp"}
   {:case :fp-ar-gap-met-but-collection-drop-too-small
    :periods [["2026-09" {:revenue 1000M :cash 950M :ar 200M}]
              ["2026-10" {:revenue 1200M :cash 1120M :ar 260M}]]
    :expected false
    :why "AR growth gap meets 10pp, but collection ratio only falls 95% to 93.3% (below 5pp)"}
   {:case :fp-revenue-not-growing
    :periods [["2026-09" {:revenue 1000M :cash 950M :ar 200M}]
              ["2026-10" {:revenue 1000M :cash 700M :ar 500M}]]
    :expected false
    :why "revenue growth must be strictly positive; flat revenue does not trigger the pattern"}])

;; ---------------------------------------------------------------------------
;; Matrix tests
;; ---------------------------------------------------------------------------

(deftest manual-je-tp-fp-matrix
  (assert-matrix "manual-je"
                 :period-end-round-manual-je
                 run-manual-je
                 manual-je-matrix))

(deftest credit-memo-tp-fp-matrix
  (assert-matrix "credit-memo"
                 :post-period-credit-memo
                 run-credit-memo
                 credit-memo-matrix))

(deftest uncollected-invoice-tp-fp-matrix
  (assert-matrix "uncollected-invoice"
                 :period-end-invoice-uncollected
                 run-uncollected
                 uncollected-matrix))

(deftest revenue-ar-cash-tp-fp-matrix
  (assert-matrix "revenue-ar-cash"
                 :revenue-ar-cash-divergence
                 run-rev-ar
                 rev-ar-matrix))

(deftest pattern-metadata-is-complete-for-catalog
  (doseq [[pattern expected-id question-fragment]
          [[manual-je/pattern
            :forensics/period-end-manual-je
            "support and approval"]
           [credit-memo/pattern
            :forensics/post-period-credit-memo
            "return, allowance, billing error, or revenue reversal"]
           [uncollected/pattern
            :forensics/period-end-invoice-uncollected
            "payment terms, customer acceptance, and collectibility"]
           [rev-ar-cash/pattern
            :forensics/revenue-ar-cash-divergence
            "payment terms and collectibility"]]]
    (is (= expected-id (:pattern/id pattern)))
    (is (= "pattern-v1" (:pattern/version pattern)))
    (is (= :financial-shenanigans (:pattern/source pattern)))
    (is (= :heuristic (:pattern/kind pattern)))
    (is (re-find (re-pattern question-fragment)
                 (:pattern/question pattern)))))
