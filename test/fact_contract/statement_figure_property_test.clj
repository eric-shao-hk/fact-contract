(ns fact-contract.statement-figure-property-test
  (:require
   [clojure.test.check.clojure-test :refer [defspec]]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fact-contract.statement-figure :as sf]))

(def ar-key [:quickbooks "sandbox" "84"])

(def accounts
  {ar-key {:account-id "84"
           :account-name "Accounts Receivable (A/R)"
           :account-type "Accounts Receivable"}})

(def fsli-definitions
  {"Trade receivables"
   {:fsli "Trade receivables"
    :classification :asset
    :normal-balance :debit
    :presentation-sign :positive}})

(def gen-amount
  (gen/fmap bigdec (gen/choose 1 1000)))

(def gen-entry
  (gen/fmap
   (fn [[amount idx]]
     {:accounting-record-ref {:accounting-system :quickbooks
               :accounting-tenant "sandbox"
               :accounting-record-type :invoice
               :accounting-record-id (str "e-" idx)}
      :txn-date "2025-12-15"
      :entry-lines [{:line-id "1"
                     :account-id "84"
                     :posting-type :debit
                     :amount amount}
                    {:line-id "2"
                     :account-id "4010"
                     :posting-type :credit
                     :amount amount}]})
   (gen/tuple gen-amount (gen/choose 0 100000))))

(def gen-entries (gen/vector gen-entry 4))

(defn- sum-amounts [entries]
  (reduce + 0M
          (map (comp :amount first :entry-lines) entries)))

(defn- figure-for [total]
  {:accounting-system :quickbooks
   :accounting-tenant "sandbox"
   :statement-type :balance-sheet
   :fsli "Trade receivables"
   :as-of "2025-12-31"
   :value total})

(defn- compose [figure entries total]
  (sf/compose-statement-figure
   {:statement-figure figure
    :fsli-definitions fsli-definitions
    :ledger-account-keys #{ar-key}
    :accounts accounts
    :entries entries
    :expected-account-population #{ar-key}
    :reported-account-balances {ar-key total}}))

(defn- extra-entry [tenant amount]
  {:accounting-record-ref {:accounting-system :quickbooks
            :accounting-tenant tenant
            :accounting-record-type :invoice
            :accounting-record-id "extra-1"}
   :txn-date "2025-12-20"
   :entry-lines [{:line-id "1"
                  :account-id "84"
                  :posting-type :debit
                  :amount amount}
                 {:line-id "2"
                  :account-id "4010"
                  :posting-type :credit
                  :amount amount}]})

(defspec reordering-entries-preserves-total-and-checks 50
  (prop/for-all [entries gen-entries]
    (let [total (sum-amounts entries)
          figure (figure-for total)
          a (compose figure entries total)
          b (compose figure (vec (reverse entries)) total)]
      (and (= :composed (:status a) (:status b))
           (= total (:entries-total a) (:entries-total b))
           (= (:checks a) (:checks b))
           (= (map :entries-balance (:account-compositions a))
              (map :entries-balance (:account-compositions b)))
           (= (set (:accounting-record-refs a))
              (set (:accounting-record-refs b)))))))

(defspec entries-after-as-of-do-not-change-result 50
  (prop/for-all [entries gen-entries
                 extra-amount gen-amount]
    (let [total (sum-amounts entries)
          figure (figure-for total)
          a (compose figure entries total)
          after (assoc (extra-entry "sandbox" extra-amount)
                       :txn-date "2026-01-02")
          b (compose figure (conj entries after) total)]
      (and (= :composed (:status a) (:status b))
           (= total (:entries-total a) (:entries-total b))
           (= (:checks a) (:checks b))
           (= (set (:accounting-record-refs a))
              (set (:accounting-record-refs b)))))))

(defspec other-tenant-entries-do-not-change-result 50
  (prop/for-all [entries gen-entries
                 extra-amount gen-amount]
    (let [total (sum-amounts entries)
          figure (figure-for total)
          a (compose figure entries total)
          b (compose figure (conj entries (extra-entry "other" extra-amount)) total)]
      (and (= :composed (:status a) (:status b))
           (= total (:entries-total a) (:entries-total b))
           (= (:checks a) (:checks b))
           (= (set (:accounting-record-refs a))
              (set (:accounting-record-refs b)))))))
