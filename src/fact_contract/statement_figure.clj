(ns fact-contract.statement-figure
  "Core composition and checks for a seller statement figure.

  This namespace composes an explicitly supplied account grouping with
  accepted accounting entries and evaluates three checks:

    tie-out      entries-total vs statement-figure value
    footing      sum of reported-account-balances vs statement-figure value
    completeness expected-account-population vs supplied account grouping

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
  [accounts scoped-entries ledger-account-key]
  (let [[_ _ account-id] ledger-account-key]
    {:ledger-account-key ledger-account-key
     :account (get accounts ledger-account-key)
     :entries-balance (domain/account-net scoped-entries account-id)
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
   :checks {}
   :exceptions exceptions
   :accounting-record-refs []})

;; ==========
;; Checks

(defn- tie-out-check
  [statement-figure entries-total]
  {:check :tie-out
   :status (if (= entries-total (:value statement-figure)) :pass :fail)
   :statement-value (:value statement-figure)
   :entries-total entries-total})

(defn- footing-check
  [statement-figure account-keys reported-account-balances]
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
                                     (map reported-account-balances account-keys))]
          {:check :footing
           :status (if (= reported-total (:value statement-figure)) :pass :fail)
           :statement-value (:value statement-figure)
           :reported-total reported-total})))))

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
    :ledger-account-keys           explicit account grouping (set/seq)
    :accounts                      ledger accounts keyed by ledger-account-key
    :entries                       domain entries (manual + automatic)
    :expected-account-population   optional expected FSLI account population
    :reported-account-balances     optional seller-provided account balances
    :claims                        optional map of claim metadata by subject

  Returns account compositions, entries-total, checks, exceptions,
  accounting record refs and the supplied claims map. No account grouping
  inference happens here; claims are echoed, not inferred or auto-filled.

  Status:
    :composed   no failed or unknown checks
    :unknown    no failed checks, but at least one optional check input missing
    :exception  invalid input / missing account / failed check

  First-slice assumption: :value, reported balances and account-net all use
  the same debit-positive sign convention."
  [{:keys [statement-figure ledger-account-keys accounts entries
           expected-account-population reported-account-balances claims]}]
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

      :else
      (let [figure-key (domain/statement-figure-key statement-figure)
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
                                             (compose-account accounts scoped k))
                                           ordered-keys)
                        entries-total (reduce + 0M (map :entries-balance compositions))
                        tie-out (tie-out-check statement-figure entries-total)
                        footing (footing-check statement-figure account-keys
                                               reported-account-balances)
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
                     :account-compositions compositions
                     :entries-total entries-total
                     :checks checks
                     :exceptions exceptions
                     :accounting-record-refs
                     (vec (distinct (map :accounting-record-ref
                                         (mapcat :postings compositions))))}))))))))))
