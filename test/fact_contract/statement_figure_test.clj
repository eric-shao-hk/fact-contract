(ns fact-contract.statement-figure-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is]]
   [fact-contract.domain :as domain]
   [fact-contract.statement-figure :as sf]))

(def ar-key [:quickbooks "sandbox" "84"])
(def other-key [:quickbooks "sandbox" "85"])

(def accounts
  {ar-key {:account-id "84"
           :account-name "Accounts Receivable (A/R)"
           :account-type "Accounts Receivable"}
   other-key {:account-id "85"
              :account-name "Accounts Receivable - Other"
              :account-type "Accounts Receivable"}})

(def fsli-definitions
  {"Trade receivables"
   {:fsli "Trade receivables"
    :classification :asset
    :normal-balance :debit
    :presentation-sign :positive}})

(def statement-figure
  {:accounting-system :quickbooks
   :accounting-tenant "sandbox"
   :statement-type :balance-sheet
   :fsli "Trade receivables"
   :as-of "2025-12-31"
   :value 800M})

(def expected-population #{ar-key})
(def reported-balances {ar-key 800M})

(def claims
  (let [scope (domain/statement-figure-key statement-figure)]
    {:statement-figure
     {:claim-owner :management
      :claim-scope scope
      :claim-provenance :seller-report
      :claim-version "2025-12-31"}
     :expected-account-population
     {:claim-owner :management
      :claim-scope scope
      :claim-provenance :tb-mapping
      :claim-version "tb-2025-12-31"}
     :reported-account-balances
     {:claim-owner :management
      :claim-scope scope
      :claim-provenance :trial-balance
      :claim-version "tb-2025-12-31"}
     :opening-account-balances
     {:claim-owner :management
      :claim-scope scope
      :claim-provenance :general-ledger
      :claim-version "gl-2025-12-31"}
     :ledger-account-keys
     {:claim-owner :fact-contract-system
      :claim-scope scope
      :claim-provenance :qbo-inference
      :claim-version "rule-v1"}}))

(defn- entry [id record-type txn-date debit-account credit-account amount]
  {:accounting-record-ref {:accounting-system :quickbooks
            :accounting-tenant "sandbox"
            :accounting-record-type record-type
            :accounting-record-id id}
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
  [(entry "m1" :manual-journal-entry "2025-12-15" "84" "4010" 700M)
   (entry "i1" :invoice "2025-12-20" "84" "4010" 300M)
   (entry "p1" :payment "2025-12-28" "1000" "84" 200M)
   (entry "a1" :invoice "2026-01-02" "84" "4010" 50M)])

(defn- compose
  ([] (compose statement-figure entries expected-population reported-balances))
  ([figure] (compose figure entries expected-population reported-balances))
  ([figure entries] (compose figure entries expected-population reported-balances))
  ([figure entries expected reported]
   (sf/compose-statement-figure
    (cond-> {:statement-figure figure
             :fsli-definitions fsli-definitions
             :ledger-account-keys #{ar-key}
             :accounts accounts
             :entries entries}
      (some? expected) (assoc :expected-account-population expected)
      (some? reported) (assoc :reported-account-balances reported)))))

(deftest compose-happy-path
  (let [{:keys [status entries-total account-compositions checks accounting-record-refs
                exceptions]
         :as result} (compose)
        composition (first account-compositions)
        postings (:postings composition)]
    (is (= :composed status))
    (is (= [:quickbooks "sandbox" :balance-sheet "Trade receivables" "2025-12-31"]
           (:statement-figure-key result)))
    (is (= 800M entries-total))
    (is (= 0M (:opening-total result)))
    (is (= 800M (:closing-total result)))
    (is (= 800M (:presentation-entries-total result)))
    (is (= 800M (:presentation-closing-total result)))
    (is (= 1 (count account-compositions)))
    (is (= ar-key (:ledger-account-key composition)))
    (is (= 0M (:opening-balance composition)))
    (is (= 800M (:entries-balance composition)))
    (is (= 800M (:closing-balance composition)))
    (is (= 3 (count postings)))
    (is (= #{:manual-journal-entry :invoice :payment}
           (set (map (comp :accounting-record-type :accounting-record-ref) postings))))
    (is (= 3 (count accounting-record-refs)))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= 800M (get-in checks [:tie-out :entries-total])))
    (is (= 0M (get-in checks [:tie-out :opening-total])))
    (is (= 800M (get-in checks [:tie-out :closing-total])))
    (is (= 800M (get-in checks [:tie-out :presentation-entries-total])))
    (is (= 800M (get-in checks [:tie-out :presentation-closing-total])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= 800M (get-in checks [:footing :reported-total])))
    (is (= 800M (get-in checks [:footing :presentation-reported-total])))
    (is (= :pass (get-in checks [:completeness :status])))
    (is (= {} (:claims result)))
    (is (empty? exceptions))
    (is (s/valid? ::sf/account-composition composition))
    (is (every? #(s/valid? ::sf/posting %) postings))
    (is (every? #(<= (compare (:txn-date %) "2025-12-31") 0) postings))))

(deftest as-of-excludes-later-entries
  (let [result (compose)
        postings (mapcat :postings (:account-compositions result))]
    (is (not-any? #(= "a1" (get-in % [:accounting-record-ref :accounting-record-id])) postings))))

(deftest other-tenant-entries-are-excluded
  (let [other-tenant-entry
        {:accounting-record-ref {:accounting-system :quickbooks
                  :accounting-tenant "other"
                  :accounting-record-type :invoice
                  :accounting-record-id "x1"}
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
    (is (= 800M (:entries-total result)))
    (is (= 3 (count postings)))
    (is (not-any? #(= "x1" (-> % :accounting-record-ref :accounting-record-id)) postings))))

(deftest tie-out-mismatch-is-exception
  (let [{:keys [status checks exceptions]}
        (compose (assoc statement-figure :value 801M)
                 entries expected-population {ar-key 801M})]
    (is (= :exception status))
    (is (= :fail (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :pass (get-in checks [:completeness :status])))
    (is (= [{:type :check-failed :check :tie-out}] exceptions))))

(deftest footing-mismatch-is-exception
  (let [{:keys [status checks exceptions]}
        (compose statement-figure entries expected-population {ar-key 850M})]
    (is (= :exception status))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :fail (get-in checks [:footing :status])))
    (is (= :pass (get-in checks [:completeness :status])))
    (is (= [{:type :check-failed :check :footing}] exceptions))))

(deftest completeness-missing-account-is-exception
  (let [{:keys [status checks exceptions]}
        (compose statement-figure entries #{ar-key other-key} reported-balances)]
    (is (= :exception status))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :fail (get-in checks [:completeness :status])))
    (is (= [other-key] (get-in checks [:completeness :missing-account-keys])))
    (is (= [{:type :check-failed :check :completeness}] exceptions))))

(deftest completeness-extra-account-is-exception
  (let [result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key other-key}
          :accounts accounts
          :entries entries
          :expected-account-population #{ar-key}
          :reported-account-balances {ar-key 800M other-key 0M}})
        checks (:checks result)]
    (is (= :exception (:status result)))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :fail (get-in checks [:completeness :status])))
    (is (= [other-key] (get-in checks [:completeness :extra-account-keys])))
    (is (= [{:type :check-failed :check :completeness}]
           (:exceptions result)))))

(deftest missing-expected-population-is-unknown
  (let [{:keys [status checks exceptions]}
        (compose statement-figure entries nil reported-balances)]
    (is (= :unknown status))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= :unknown (get-in checks [:completeness :status])))
    (is (= :expected-account-population-not-provided
           (get-in checks [:completeness :reason])))
    (is (empty? exceptions))))

(deftest missing-reported-balances-is-unknown
  (let [{:keys [status checks exceptions]}
        (compose statement-figure entries expected-population nil)]
    (is (= :unknown status))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= :unknown (get-in checks [:footing :status])))
    (is (= :reported-account-balances-not-provided
           (get-in checks [:footing :reason])))
    (is (= :pass (get-in checks [:completeness :status])))
    (is (empty? exceptions))))

(deftest partially-missing-reported-balances-is-unknown
  (let [{:keys [status checks]}
        (compose statement-figure entries expected-population {other-key 0M})]
    (is (= :unknown status))
    (is (= :unknown (get-in checks [:footing :status])))
    (is (= :reported-account-balances-missing-keys
           (get-in checks [:footing :reason])))
    (is (= [ar-key] (get-in checks [:footing :missing-account-keys])))))

(deftest missing-account-is-exception
  (let [missing-key [:quickbooks "sandbox" "999"]
        {:keys [status exceptions]}
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key missing-key}
          :accounts accounts
          :entries entries})]
    (is (= :exception status))
    (is (= [{:type :missing-account :ledger-account-key missing-key}]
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
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{}
          :accounts accounts
          :entries entries})]
    (is (= :exception status))
    (is (= [{:type :no-ledger-account-keys}] exceptions))))

(deftest claims-metadata-is-echoed
  (let [result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :expected-account-population expected-population
          :reported-account-balances reported-balances
          :claims claims})]
    (is (= :composed (:status result)))
    (is (= claims (:claims result)))))

(deftest invalid-claims-is-exception
  (let [bad-claims (assoc-in claims [:statement-figure :claim-owner] :system)
        result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :expected-account-population expected-population
          :reported-account-balances reported-balances
          :claims bad-claims})]
    (is (= :exception (:status result)))
    (is (= [{:type :invalid-claims}] (:exceptions result)))
    (is (= bad-claims (:claims result)))))

(deftest unknown-claim-subject-is-invalid-claims
  (let [bad-claims (assoc claims :unknown-subject (:statement-figure claims))
        result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :expected-account-population expected-population
          :reported-account-balances reported-balances
          :claims bad-claims})]
    (is (= :exception (:status result)))
    (is (= [{:type :invalid-claims}] (:exceptions result)))
    (is (= bad-claims (:claims result)))))

(deftest claim-scope-mismatch-is-exception
  (let [figure-key (domain/statement-figure-key statement-figure)
        wrong-scope [:quickbooks "other-tenant" :balance-sheet
                     "Trade receivables" "2024-12-31"]
        bad-claims (-> claims
                       (assoc-in [:statement-figure :claim-scope] wrong-scope)
                       (assoc-in [:expected-account-population :claim-scope]
                                 wrong-scope))
        result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :expected-account-population expected-population
          :reported-account-balances reported-balances
          :claims bad-claims})]
    (is (= :exception (:status result)))
    (is (= {:type :invalid-claim-scope
            :subject :expected-account-population
            :expected figure-key
            :actual wrong-scope}
           (first (:exceptions result))))
    (is (= 2 (count (:exceptions result))))
    (is (= bad-claims (:claims result)))))

(def ap-key [:quickbooks "sandbox" "33"])
(def ap-account {:account-id "33"
                 :account-name "Accounts Payable (A/P)"
                 :account-type "Accounts Payable"})
(def ap-fsli-definitions
  {"Accounts Payable"
   {:fsli "Accounts Payable"
    :classification :liability
    :normal-balance :credit
    :presentation-sign :positive}})
(def ap-figure
  {:accounting-system :quickbooks
   :accounting-tenant "sandbox"
   :statement-type :balance-sheet
   :fsli "Accounts Payable"
   :as-of "2025-12-31"
   :value 1602.67M})
(def ap-entry
  (entry "b1" :bill "2025-12-20" "6000" "33" 1602.67M))

(deftest credit-normal-liability-composes-on-positive-presentation
  (let [result
        (sf/compose-statement-figure
         {:statement-figure ap-figure
          :fsli-definitions ap-fsli-definitions
          :ledger-account-keys #{ap-key}
          :accounts {ap-key ap-account}
          :entries [ap-entry]
          :expected-account-population #{ap-key}
          :reported-account-balances {ap-key -1602.67M}})
        checks (:checks result)]
    (is (= :composed (:status result)))
    (is (= -1602.67M (:entries-total result)))
    (is (= 1602.67M (:presentation-entries-total result)))
    (is (= -1602.67M (get-in result [:account-compositions 0 :entries-balance])))
    (is (= :pass (get-in checks [:tie-out :status])))
    (is (= 1602.67M (get-in checks [:tie-out :presentation-entries-total])))
    (is (= :pass (get-in checks [:footing :status])))
    (is (= -1602.67M (get-in checks [:footing :reported-total])))
    (is (= 1602.67M (get-in checks [:footing :presentation-reported-total])))))

(deftest negative-presentation-sign-flips-displayed-value
  (let [result
        (sf/compose-statement-figure
         {:statement-figure (assoc ap-figure :value -1602.67M)
          :fsli-definitions {"Accounts Payable"
                             {:fsli "Accounts Payable"
                              :classification :liability
                              :normal-balance :credit
                              :presentation-sign :negative}}
          :ledger-account-keys #{ap-key}
          :accounts {ap-key ap-account}
          :entries [ap-entry]
          :expected-account-population #{ap-key}
          :reported-account-balances {ap-key -1602.67M}})]
    (is (= :composed (:status result)))
    (is (= -1602.67M (:presentation-entries-total result)))
    (is (= :pass (get-in result [:checks :tie-out :status])))
    (is (= :pass (get-in result [:checks :footing :status])))))

(deftest missing-fsli-definition-is-exception
  (let [result
        (sf/compose-statement-figure
         {:statement-figure ap-figure
          :fsli-definitions {}
          :ledger-account-keys #{ap-key}
          :accounts {ap-key ap-account}
          :entries [ap-entry]})]
    (is (= :exception (:status result)))
    (is (= [{:type :missing-fsli-definition
             :fsli "Accounts Payable"}]
           (:exceptions result)))))

(deftest invalid-fsli-definitions-is-exception
  (let [result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions {"Trade receivables"
                             {:fsli "Trade receivables"
                              :classification :asset
                              :normal-balance :debit}}
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries})]
    (is (= :exception (:status result)))
    (is (= [{:type :invalid-fsli-definitions}]
           (:exceptions result)))))

(deftest opening-balance-plus-entries-composes-closing-total
  (let [figure (assoc statement-figure :value 900M)
        result
        (sf/compose-statement-figure
         {:statement-figure figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :opening-account-balances {ar-key 100M}
          :expected-account-population #{ar-key}
          :reported-account-balances {ar-key 900M}})
        composition (first (:account-compositions result))
        tie-out (:tie-out (:checks result))]
    (is (= :composed (:status result)))
    (is (= 800M (:entries-total result)))
    (is (= 100M (:opening-total result)))
    (is (= 900M (:closing-total result)))
    (is (= 900M (:presentation-closing-total result)))
    (is (= 100M (:opening-balance composition)))
    (is (= 800M (:entries-balance composition)))
    (is (= 900M (:closing-balance composition)))
    (is (= :pass (:status tie-out)))
    (is (= 900M (:closing-total tie-out)))
    (is (= 900M (:presentation-closing-total tie-out)))))

(deftest credit-normal-opening-plus-entries-present-positively
  (let [period-entry (entry "b2" :bill "2025-12-21" "6000" "33" 1209.73M)
        result
        (sf/compose-statement-figure
         {:statement-figure ap-figure
          :fsli-definitions ap-fsli-definitions
          :ledger-account-keys #{ap-key}
          :accounts {ap-key ap-account}
          :entries [period-entry]
          :opening-account-balances {ap-key -392.94M}
          :expected-account-population #{ap-key}
          :reported-account-balances {ap-key -1602.67M}})]
    (is (= :composed (:status result)))
    (is (= -1209.73M (:entries-total result)))
    (is (= -392.94M (:opening-total result)))
    (is (= -1602.67M (:closing-total result)))
    (is (= 1602.67M (:presentation-closing-total result)))
    (is (= :pass (get-in result [:checks :tie-out :status])))
    (is (= :pass (get-in result [:checks :footing :status])))))

(deftest invalid-opening-account-balances-is-exception
  (let [result
        (sf/compose-statement-figure
         {:statement-figure statement-figure
          :fsli-definitions fsli-definitions
          :ledger-account-keys #{ar-key}
          :accounts accounts
          :entries entries
          :opening-account-balances {ar-key "not-a-decimal"}})]
    (is (= :exception (:status result)))
    (is (= [{:type :invalid-opening-account-balances}]
           (:exceptions result)))))
