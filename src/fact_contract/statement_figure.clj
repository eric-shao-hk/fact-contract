(ns fact-contract.statement-figure
  "Core composition for a seller statement figure.

  This namespace composes an explicitly supplied account grouping with
  accepted source entries. It does not infer which accounts belong to a
  figure: QBO inference will live in the QBO adapter and feed this core
  operation; other systems may supply explicit groupings directly."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain :as domain]))

;; ==========
;; Result shapes

(s/def ::source ::domain/source)

(s/def ::posting
  (s/keys :req-un [::source
                   ::domain/txn-date
                   ::domain/line-id
                   ::domain/posting-type
                   ::domain/amount]))

(s/def ::postings
  (s/coll-of ::posting :kind vector?))

(s/def ::balance decimal?)

(s/def ::account-composition
  (s/keys :req-un [::domain/source-account-key
                   ::domain/account
                   ::balance
                   ::postings]))

;; ==========
;; Pure helpers

(defn- on-or-before? [date as-of]
  (not (pos? (compare date as-of))))

(defn- entries-in-scope
  "Accepted entries for the figure's source and as-of date."
  [entries source-system source-tenant as-of]
  (filter (fn [entry]
            (and (= source-system (get-in entry [:source :source-system]))
                 (= source-tenant (get-in entry [:source :source-tenant]))
                 (on-or-before? (:txn-date entry) as-of)))
          entries))

(defn- postings-for-account
  "Every posting line hitting account-id in the given scoped entries.
  Source ref is copied from the parent entry; it is not stored on the line."
  [scoped-entries account-id]
  (vec (for [entry scoped-entries
             line (:entry-lines entry)
             :when (= account-id (:account-id line))]
         {:source (:source entry)
          :txn-date (:txn-date entry)
          :line-id (:line-id line)
          :posting-type (:posting-type line)
          :amount (:amount line)})))

(defn- compose-account
  [accounts scoped-entries source-account-key]
  (let [[_ _ account-id] source-account-key]
    {:source-account-key source-account-key
     :account (get accounts source-account-key)
     :balance (domain/account-net scoped-entries account-id)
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
  [statement-figure exceptions]
  {:status :exception
   :statement-figure statement-figure
   :statement-figure-key (domain/statement-figure-key statement-figure)
   :exceptions exceptions
   :account-compositions []
   :source-refs []})

(defn compose-statement-figure
  "Compose a statement figure from an explicit source-account grouping.

  Input:
    :statement-figure      balance-sheet statement figure (see domain spec)
    :source-account-keys   explicit account grouping (set/seq of source-account-key)
    :accounts              source accounts keyed by source-account-key
    :entries               domain entries (manual + automatic)

  Returns account compositions, computed total, tie-out check, exceptions
  and source refs. No account grouping inference happens here.

  First-slice assumptions:
    - only balance-sheet closing figures
    - :value and account-net use the same debit-positive sign convention
    - completeness/footing checks and review record come in later steps"
  [{:keys [statement-figure source-account-keys accounts entries]}]
  (let [account-keys (set source-account-keys)
        invalid (invalid-entries entries)]
    (cond
      (not (s/valid? ::domain/statement-figure statement-figure))
      (exception-result statement-figure [{:type :invalid-statement-figure}])

      (empty? account-keys)
      (exception-result statement-figure [{:type :no-source-account-keys}])

      (seq invalid)
      (exception-result statement-figure invalid)

      :else
      (let [missing (remove #(contains? accounts %) account-keys)]
        (if (seq missing)
          (exception-result
           statement-figure
           (mapv (fn [k]
                   {:type :missing-account
                    :source-account-key k})
                 (sort-by pr-str missing)))
          (let [ordered-keys (sort-by pr-str account-keys)
                scoped (vec (entries-in-scope entries
                                              (:source-system statement-figure)
                                              (:source-tenant statement-figure)
                                              (:as-of statement-figure)))
                compositions (mapv (fn [k]
                                     (compose-account accounts scoped k))
                                   ordered-keys)
                computed-total (reduce + 0M (map :balance compositions))
                tie-out (if (= computed-total (:value statement-figure))
                          {:check :tie-out
                           :status :pass
                           :statement-value (:value statement-figure)
                           :computed-total computed-total}
                          {:check :tie-out
                           :status :fail
                           :statement-value (:value statement-figure)
                           :computed-total computed-total})
                exceptions (if (= :fail (:status tie-out))
                             [{:type :check-failed :check :tie-out}]
                             [])
                status (if (seq exceptions) :exception :composed)]
            {:status status
             :statement-figure statement-figure
             :statement-figure-key (domain/statement-figure-key statement-figure)
             :account-compositions compositions
             :computed-total computed-total
             :checks {:tie-out tie-out}
             :exceptions exceptions
             :source-refs (vec (distinct (map :source
                                              (mapcat :postings compositions))))}))))))
