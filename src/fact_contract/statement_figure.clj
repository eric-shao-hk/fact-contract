(ns fact-contract.statement-figure
  "Core composition and checks for a seller statement figure.

  This namespace composes an explicitly supplied account grouping with
  accepted accounting entries and evaluates three checks:

    tie-out      entries-total vs statement-figure value
    footing      sum of reported-account-balances vs statement-figure value
    completeness expected-account-population vs supplied account grouping

  Ledger amounts stay debit-positive. tie-out and footing convert them to
  the figure's presentation sign using the FSLI definition's normal-balance
  and presentation-sign before comparing with the statement value.

  It does not infer which accounts belong to a figure: QBO inference lives
  in the QBO adapter and feeds this core operation; other systems may supply
  explicit groupings directly."
  (:require
   [clojure.set :as set]
   [clojure.spec.alpha :as s]
   [fact-contract.domain :as domain]))

;; ==========
;; Input and result shapes

(s/def ::account-keys
  (s/coll-of ::domain/ledger-account-key :kind set?))

(s/def ::expected-account-population ::account-keys)

(s/def ::reported-account-balances
  (s/map-of ::domain/ledger-account-key decimal?))

(s/def ::opening-account-balances
  (s/map-of ::domain/ledger-account-key decimal?))

(s/def ::accounting-record-ref ::domain/accounting-record-ref)

(s/def ::posting
  (s/keys :req-un [::accounting-record-ref
                   ::domain/txn-date
                   ::domain/line-id
                   ::domain/posting-type
                   ::domain/amount]))

(s/def ::postings
  (s/coll-of ::posting :kind vector?))

(s/def ::entries-balance decimal?)

(s/def ::account-composition
  (s/keys :req-un [::domain/ledger-account-key
                   ::domain/account
                   ::entries-balance
                   ::postings]))

;; ==========
;; Pure helpers

(defn- on-or-before? [date as-of]
  (not (pos? (compare date as-of))))

(defn- entries-in-scope
  "Accepted entries for the figure's accounting system and as-of date."
  [entries accounting-system accounting-tenant as-of]
  (filter (fn [entry]
            (and (= accounting-system (get-in entry [:accounting-record-ref :accounting-system]))
                 (= accounting-tenant (get-in entry [:accounting-record-ref :accounting-tenant]))
                 (on-or-before? (:txn-date entry) as-of)))
          entries))

(defn- postings-for-account
  "Every posting line hitting account-id in the given scoped entries.
  Source ref is copied from the parent entry; it is not stored on the line."
  [scoped-entries account-id]
  (vec (for [entry scoped-entries
             line (:entry-lines entry)
             :when (= account-id (:account-id line))]
         {:accounting-record-ref (:accounting-record-ref entry)
          :txn-date (:txn-date entry)
          :line-id (:line-id line)
          :posting-type (:posting-type line)
          :amount (:amount line)})))

(defn- compose-account
  [accounts scoped-entries opening-account-balances ledger-account-key]
  (let [[_ _ account-id] ledger-account-key
        opening-balance (get opening-account-balances ledger-account-key 0M)
        entries-balance (domain/account-net scoped-entries account-id)]
    {:ledger-account-key ledger-account-key
     :account (get accounts ledger-account-key)
     :opening-balance opening-balance
     :entries-balance entries-balance
     :closing-balance (+ opening-balance entries-balance)
     :postings (postings-for-account scoped-entries account-id)}))

(defn- invalid-entries
  [entries]
  (vec (keep-indexed
        (fn [index entry]
          (let [{:keys [accepted? reasons]} (domain/accept-entry entry)]
            (when-not accepted?
              {:type :invalid-entry
               :index index
               :reasons reasons})))
        entries)))

(defn- exception-result
  [statement-figure claims exceptions]
  {:status :exception
   :statement-figure statement-figure
   :statement-figure-key (domain/statement-figure-key statement-figure)
   :claims claims
   :account-compositions []
   :entries-total nil
   :opening-total nil
   :closing-total nil
   :presentation-entries-total nil
   :presentation-closing-total nil
   :checks {}
   :exceptions exceptions
   :accounting-record-refs []})

;; ==========
;; Checks

(defn- presentation-total
  "Convert a debit-positive ledger total to the figure's presented sign."
  [{:keys [normal-balance presentation-sign]} debit-positive-total]
  (let [normal-signed (if (= :debit normal-balance)
                        debit-positive-total
                        (- debit-positive-total))]
    (if (= :positive presentation-sign)
      normal-signed
      (- normal-signed))))

(defn- tie-out-check
  [statement-figure entries-total opening-total closing-total fsli-definition]
  (let [presented-entries (presentation-total fsli-definition entries-total)
        presented-closing (presentation-total fsli-definition closing-total)]
    {:check :tie-out
     :status (if (= presented-closing (:value statement-figure)) :pass :fail)
     :statement-value (:value statement-figure)
     :entries-total entries-total
     :opening-total opening-total
     :closing-total closing-total
     :presentation-entries-total presented-entries
     :presentation-closing-total presented-closing}))

(defn- footing-check
  [statement-figure account-keys reported-account-balances fsli-definition]
  (if (nil? reported-account-balances)
    {:check :footing
     :status :unknown
     :reason :reported-account-balances-not-provided}
    (let [missing (remove #(contains? reported-account-balances %) account-keys)]
      (if (seq missing)
        {:check :footing
         :status :unknown
         :reason :reported-account-balances-missing-keys
         :missing-account-keys (vec (sort-by pr-str missing))}
        (let [reported-total (reduce + 0M
                                     (map reported-account-balances account-keys))
              presented (presentation-total fsli-definition reported-total)]
          {:check :footing
           :status (if (= presented (:value statement-figure)) :pass :fail)
           :statement-value (:value statement-figure)
           :reported-total reported-total
           :presentation-reported-total presented})))))

(defn- completeness-check
  [account-keys expected-account-population]
  (if (nil? expected-account-population)
    {:check :completeness
     :status :unknown
     :reason :expected-account-population-not-provided}
    (let [expected (set expected-account-population)
          missing (set/difference expected account-keys)
          extra (set/difference account-keys expected)]
      {:check :completeness
       :status (if (and (empty? missing) (empty? extra)) :pass :fail)
       :missing-account-keys (vec (sort-by pr-str missing))
       :extra-account-keys (vec (sort-by pr-str extra))})))

(defn- check-failures
  [checks]
  (vec (for [[check-name result] checks
             :when (= :fail (:status result))]
         {:type :check-failed
          :check check-name})))

(defn compose-statement-figure
  "Compose a statement figure and run tie-out, footing and completeness.

  Input:
    :statement-figure              balance-sheet figure (see domain spec)
    :fsli-definitions              FSLI definitions keyed by fslis
    :ledger-account-keys           explicit account grouping (set/seq)
    :accounts                      ledger accounts keyed by ledger-account-key
    :entries                       domain entries (manual + automatic)
    :opening-account-balances      optional debit-positive opening balances
    :expected-account-population   optional expected FSLI account population
    :reported-account-balances     optional seller-provided account balances
    :claims                        optional map of claim metadata by subject

  Returns account compositions, entries-total, opening-total, closing-total,
  presentation totals, checks, exceptions, accounting record refs and the
  supplied claims map. No account grouping inference happens here; claims
  are echoed, not inferred or auto-filled.

  Status:
    :composed   no failed or unknown checks
    :unknown    no failed checks, but at least one optional check input missing
    :exception  invalid input / missing account / missing FSLI definition /
                failed check

  Ledger totals remain debit-positive in account-compositions, entries-total,
  opening-total, closing-total and reported-total. closing-total is
  opening-total plus entries-total; missing opening keys default to zero.
  tie-out and footing convert ledger totals to the figure's presentation sign
  before comparing with the statement value."
  [{:keys [statement-figure fsli-definitions ledger-account-keys accounts entries
           opening-account-balances expected-account-population
           reported-account-balances claims]}]
  (let [account-keys (set ledger-account-keys)
        invalid (invalid-entries entries)
        expected (when (some? expected-account-population)
                   (set expected-account-population))
        claims (or claims {})]
    (cond
      (not (s/valid? ::domain/statement-figure statement-figure))
      (exception-result statement-figure claims [{:type :invalid-statement-figure}])

      (not (s/valid? ::domain/claims claims))
      (exception-result statement-figure claims [{:type :invalid-claims}])

      (and (some? opening-account-balances)
           (not (s/valid? ::opening-account-balances opening-account-balances)))
      (exception-result statement-figure claims
                        [{:type :invalid-opening-account-balances}])

      (not (s/valid? ::domain/fsli-definitions fsli-definitions))
      (exception-result statement-figure claims [{:type :invalid-fsli-definitions}])

      (nil? (get fsli-definitions (:fsli statement-figure)))
      (exception-result statement-figure claims
                        [{:type :missing-fsli-definition
                          :fsli (:fsli statement-figure)}])

      :else
      (let [figure-key (domain/statement-figure-key statement-figure)
            fsli-definition (get fsli-definitions (:fsli statement-figure))
            scope-mismatches (vec (for [[subject claim]
                                      (sort-by (comp str key) claims)
                                      :when (not= figure-key (:claim-scope claim))]
                                  {:type :invalid-claim-scope
                                   :subject subject
                                   :expected figure-key
                                   :actual (:claim-scope claim)}))]
        (if (seq scope-mismatches)
          (exception-result statement-figure claims scope-mismatches)
          (if (empty? account-keys)
            (exception-result statement-figure claims [{:type :no-ledger-account-keys}])
            (if (seq invalid)
              (exception-result statement-figure claims invalid)
              (let [missing (remove #(contains? accounts %) account-keys)]
                (if (seq missing)
                  (exception-result
                   statement-figure claims
                   (mapv (fn [k]
                           {:type :missing-account
                            :ledger-account-key k})
                         (sort-by pr-str missing)))
                  (let [ordered-keys (sort-by pr-str account-keys)
                        scoped (vec (entries-in-scope entries
                                                      (:accounting-system statement-figure)
                                                      (:accounting-tenant statement-figure)
                                                      (:as-of statement-figure)))
                        compositions (mapv (fn [k]
                                             (compose-account accounts scoped
                                                              opening-account-balances k))
                                           ordered-keys)
                        entries-total (reduce + 0M (map :entries-balance compositions))
                        opening-total (reduce + 0M (map :opening-balance compositions))
                        closing-total (+ opening-total entries-total)
                        presentation-entries-total (presentation-total fsli-definition
                                                                       entries-total)
                        presentation-closing-total (presentation-total fsli-definition
                                                                       closing-total)
                        tie-out (tie-out-check statement-figure entries-total
                                               opening-total closing-total
                                               fsli-definition)
                        footing (footing-check statement-figure account-keys
                                               reported-account-balances
                                               fsli-definition)
                        completeness (completeness-check account-keys expected)
                        checks {:tie-out tie-out
                                :footing footing
                                :completeness completeness}
                        exceptions (check-failures checks)
                        status (cond
                                 (seq exceptions) :exception
                                 (some #(= :unknown (:status %)) (vals checks)) :unknown
                                 :else :composed)]
                    {:status status
                     :statement-figure statement-figure
                     :statement-figure-key figure-key
                     :claims claims
                     :fsli-definition fsli-definition
                     :account-compositions compositions
                     :entries-total entries-total
                     :opening-total opening-total
                     :closing-total closing-total
                     :presentation-entries-total presentation-entries-total
                     :presentation-closing-total presentation-closing-total
                     :checks checks
                     :exceptions exceptions
                     :accounting-record-refs
                     (vec (distinct (map :accounting-record-ref
                                         (mapcat :postings compositions))))}))))))))))
