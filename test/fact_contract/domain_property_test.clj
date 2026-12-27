(ns fact-contract.domain-property-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test.check.clojure-test :refer [defspec]]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fact-contract.domain :as domain]))

(def gen-account-id
  (gen/elements ["4010" "1200" "5000" "9999"]))

(def gen-amount
  (gen/fmap bigdec (gen/choose 1 1000000)))

(def gen-entry
  (gen/fmap
   (fn [[amount account-a account-b]]
     {:accounting-record-ref {:accounting-system :quickbooks
               :accounting-tenant "sandbox"
               :accounting-record-type :manual-or-adjusting-journal-entry
               :accounting-record-id "sample-1"}
      :txn-date "2025-03-22"
      :entry-lines [{:line-id "1"
                     :account-id account-a
                     :posting-type :debit
                     :amount amount}
                    {:line-id "2"
                     :account-id account-b
                     :posting-type :credit
                     :amount amount}]})
   (gen/tuple gen-amount gen-account-id gen-account-id)))

(defn account-ids [entry]
  (set (map :account-id (:entry-lines entry))))

(defspec accepted-entry-is-valid-and-balanced 100
  (prop/for-all [entry gen-entry]
    (let [result (domain/accept-entry entry)]
      (and (s/valid? :fact-contract.domain/entry entry)
           (:accepted? result)
           (= entry (:entry result))))))

(defspec reordering-lines-does-not-change-account-net 100
  (prop/for-all [entry gen-entry]
    (let [reordered (update entry :entry-lines #(vec (reverse %)))]
      (every? (fn [id]
                (= (domain/account-net [entry] id)
                   (domain/account-net [reordered] id)))
              (account-ids entry)))))

(defspec account-net-sums-to-zero 100
  (prop/for-all [entry gen-entry]
    (zero? (reduce + 0 (map #(domain/account-net [entry] %)
                            (account-ids entry))))))

(defspec unbalanced-entry-is-rejected 100
  (prop/for-all [entry gen-entry]
    (let [unbalanced (update-in entry [:entry-lines 0 :amount] inc)]
      (= {:accepted? false :reasons [:unbalanced]}
         (domain/accept-entry unbalanced)))))

(defspec missing-accounting-record-is-rejected 100
  (prop/for-all [entry gen-entry]
    (= {:accepted? false :reasons [:invalid-shape]}
       (domain/accept-entry (dissoc entry :accounting-record-ref)))))
