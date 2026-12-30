(ns fact-contract.forensics.period-end-invoice-uncollected-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]
   [fact-contract.forensics.period-end-invoice-uncollected :as uncollected]))

(defn- fixture [name]
  (-> (io/resource (str "fixtures/" name)) slurp edn/read-string))

(defn- normalized-invoices []
  (let [snapshot (fixture "qbo-invoices.edn")]
    (mapv #(qbo/normalize-invoice {:snapshot snapshot :row %})
          (:invoices snapshot))))

(defn- normalized-payments []
  (let [snapshot (fixture "qbo-payments.edn")]
    (mapv #(qbo/normalize-payment {:snapshot snapshot :row %})
          (:payments snapshot))))

(defn- post-period-payment [id date invoice-id]
  (qbo/normalize-payment
   {:snapshot {:snapshot-id "synthetic-post-period-payment"
               :captured-at "2026-12-30T00:00:00Z"}
    :row {:Id id
          :TxnDate date
          :CustomerRef {:value "2" :name "Beta"}
          :TotalAmt "5000.00"
          :UnappliedAmt "0.00"
          :LinkedTxn [{:TxnId invoice-id :TxnType "Invoice"}]}}))

(deftest uncollected-period-end-invoice-produces-finding
  (let [findings (uncollected/uncollected-findings
                  {:invoices (normalized-invoices)
                   :payments (normalized-payments)}
                  {:period-end "2026-11-30"})
        f (first findings)]
    (is (= 1 (count findings)))
    (is (s/valid? ::claim/finding f))
    (is (= "1002|:forensics/period-end-invoice-uncollected|pattern-v1"
           (:finding/id f)))
    (is (= :period-end-invoice-uncollected (:finding/type f)))
    (is (= :open (:finding/status f)))
    (is (= :forensics/period-end-invoice-uncollected
           (get-in f [:finding/rule :rule/id])))
    (is (re-find #"1002" (:finding/message f)))
    (is (re-find #"5000" (:finding/message f)))
    (is (re-find #"payment terms, customer acceptance, and collectibility"
                 (:finding/question f)))
    (is (= ["1002"] (mapv :evidence/record-id (:finding/evidence-refs f))))))

(deftest post-period-linked-payment-settles-finding
  (let [payment (post-period-payment "503" "2026-12-05" "1002")]
    (is (empty? (uncollected/uncollected-findings
                 {:invoices (normalized-invoices)
                  :payments (conj (normalized-payments) payment)}
                 {:period-end "2026-11-30"}))))
  (testing "payment after collection window does not settle by the cutoff"
    (let [late-payment (post-period-payment "504" "2027-02-01" "1002")]
      (is (= 1 (count (uncollected/uncollected-findings
                       {:invoices (normalized-invoices)
                        :payments (conj (normalized-payments) late-payment)}
                       {:period-end "2026-11-30"})))))))

(deftest windows-and-threshold-filter-findings
  (let [input {:invoices (normalized-invoices)
               :payments (normalized-payments)}]
    (is (empty? (uncollected/uncollected-findings
                 input {:period-end "2026-11-30" :invoice-window-days 2})))
    (is (empty? (uncollected/uncollected-findings
                 input {:period-end "2026-11-30" :min-open-balance 6000M})))))

(deftest pattern-validates-inputs
  (let [input {:invoices (normalized-invoices)
               :payments (normalized-payments)}]
    (is (thrown? clojure.lang.ExceptionInfo
                 (uncollected/uncollected-findings input {})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (uncollected/uncollected-findings
                  input {:period-end "2026-11-30" :collection-window-days -1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (uncollected/uncollected-findings
                  (update input :invoices
                          #(mapv (fn [inv] (dissoc inv :invoice/evidence-ref)) %))
                  {:period-end "2026-11-30"})))))
