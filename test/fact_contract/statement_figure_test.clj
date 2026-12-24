(ns fact-contract.statement-figure-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.statement-figure :as sf]))

(def ar-key [:quickbooks "sandbox" "84"])

(def accounts
  {ar-key {:account-id "84"
           :account-name "Accounts Receivable (A/R)"
           :account-type "Accounts Receivable"}})

(def statement-figure
  {:source-system :quickbooks
   :source-tenant "sandbox"
   :statement-type :balance-sheet
   :fsli "Trade receivables"
   :as-of "2025-12-31"
   :value 800M})

(defn- entry [id record-type txn-date debit-account credit-account amount]
  {:source {:source-system :quickbooks
            :source-tenant "sandbox"
            :source-record-type record-type
            :source-record-id id}
   :txn-date txn-date
   :entry-lines [{:line-id "1"
                  :account-id debit-account
                  :posting-type :debit
                  :amount amount}
                 {:line-id "2"
                  :account-id credit-account
                  :posting-type :credit
                  :amount amount}]})

(def entries
  [(entry "m1" :journal-entry "2025-12-15" "84" "4010" 700M)
   (entry "i1" :invoice "2025-12-20" "84" "4010" 300M)
   (entry "p1" :payment "2025-12-28" "1000" "84" 200M)
   (entry "a1" :invoice "2026-01-02" "84" "4010" 50M)])

(defn- compose
  ([] (compose statement-figure entries))
  ([figure] (compose figure entries))
  ([figure entries]
   (sf/compose-statement-figure
    {:statement-figure figure
     :source-account-keys #{ar-key}
     :accounts accounts
     :entries entries})))

(deftest compose-happy-path
  (let [{:keys [status computed-total account-compositions checks source-refs
                exceptions]
         :as result} (compose)
        composition (first account-compositions)
        postings (:postings composition)]
    (is (= :composed status))
    (is (= [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"]
           (:statement-figure-key result)))
    (is (= 800M computed-total))
    (is (= 1 (count account-compositions)))
    (is (= ar-key (:source-account-key composition)))
    (is (= 800M (:balance composition)))
    (is (= 3 (count postings)))
    (is (= #{:journal-entry :invoice :payment}
           (set (map (comp :source-record-type :source) postings))))
    (is (= 3 (count source-refs)))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= 800M (get-in checks [:tie-out :statement-value])))
    (is (= 800M (get-in checks [:tie-out :computed-total])))
    (is (empty? exceptions))
    (is (s/valid? ::sf/account-composition composition))
    (is (every? #(s/valid? ::sf/posting %) postings))
    (is (every? #(<= (compare (:txn-date %) "2025-12-31") 0) postings))))

(deftest as-of-excludes-later-entries
  (let [result (compose)
        postings (mapcat :postings (:account-compositions result))]
    (is (not-any? #(= "a1" (get-in % [:source :source-record-id])) postings))))

(deftest other-tenant-entries-are-excluded
  (let [other-tenant-entry
        {:source {:source-system :quickbooks
                  :source-tenant "other"
                  :source-record-type :invoice
                  :source-record-id "x1"}
         :txn-date "2025-12-20"
         :entry-lines [{:line-id "1"
                        :account-id "84"
                        :posting-type :debit
                        :amount 1000M}
                       {:line-id "2"
                        :account-id "4010"
                        :posting-type :credit
                        :amount 1000M}]}
        result (compose statement-figure (conj entries other-tenant-entry))
        postings (mapcat :postings (:account-compositions result))]
    (is (= :composed (:status result)))
    (is (= 800M (:computed-total result)))
    (is (= 3 (count postings)))
    (is (not-any? #(= "x1" (-> % :source :source-record-id)) postings))))

(deftest tie-out-mismatch-is-exception
  (let [{:keys [status checks exceptions]}
        (compose (assoc statement-figure :value 801M))]
    (is (= :exception status))
    (is (= :fail (get-in checks [:tie-out :status])))
    (is (= [{:type :check-failed :check :tie-out}] exceptions))))

(deftest missing-account-is-exception
  (let [missing-key [:quickbooks "sandbox" "999"]
        {:keys [status exceptions]}
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :source-account-keys #{ar-key missing-key}
          :accounts accounts
          :entries entries})]
    (is (= :exception status))
    (is (= [{:type :missing-account :source-account-key missing-key}]
           exceptions))))

(deftest invalid-entry-is-exception
  (let [bad (assoc-in (first entries) [:entry-lines 0 :amount] 1M)
        {:keys [status exceptions]} (compose statement-figure [bad])]
    (is (= :exception status))
    (is (= {:type :invalid-entry :index 0 :reasons [:unbalanced]}
           (first exceptions)))))

(deftest empty-account-grouping-is-exception
  (let [{:keys [status exceptions]}
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :source-account-keys #{}
          :accounts accounts
          :entries entries})]
    (is (= :exception status))
    (is (= [{:type :no-source-account-keys}] exceptions))))
