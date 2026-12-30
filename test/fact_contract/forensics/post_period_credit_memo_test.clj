(ns fact-contract.forensics.post-period-credit-memo-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.adapters.qbo :as qbo]
   [fact-contract.core.claim :as claim]
   [fact-contract.forensics.post-period-credit-memo :as cm-pattern]))

(defn- fixture [name]
  (-> (io/resource (str "fixtures/" name)) slurp edn/read-string))

(defn- normalized-invoices []
  (let [snapshot (fixture "qbo-invoices.edn")]
    (mapv #(qbo/normalize-invoice {:snapshot snapshot :row %})
          (:invoices snapshot))))

(defn- normalized-credit-memos []
  (let [snapshot (fixture "qbo-credit-memos.edn")]
    (mapv #(qbo/normalize-credit-memo {:snapshot snapshot :row %})
          (:credit-memos snapshot))))

(deftest post-period-credit-memo-produces-finding
  (let [findings (cm-pattern/post-period-credit-memo-findings
                  {:invoices (normalized-invoices)
                   :credit-memos (normalized-credit-memos)}
                  {:period-end "2026-11-30"})
        f (first findings)]
    (is (= 1 (count findings)))
    (is (s/valid? ::claim/finding f))
    (is (= "7001|:forensics/post-period-credit-memo|pattern-v1"
           (:finding/id f)))
    (is (= :post-period-credit-memo (:finding/type f)))
    (is (= :open (:finding/status f)))
    (is (= :forensics/post-period-credit-memo
           (get-in f [:finding/rule :rule/id])))
    (is (re-find #"7001" (:finding/message f)))
    (is (re-find #"3 day" (:finding/message f)))
    (is (re-find #"1002" (:finding/message f)))
    (is (re-find #"return, allowance, billing error, or revenue reversal"
                 (:finding/question f)))
    (is (= #{"7001" "1002"}
           (set (map :evidence/record-id (:finding/evidence-refs f)))))))

(deftest pattern-windows-and-threshold-filter-findings
  (let [input {:invoices (normalized-invoices)
               :credit-memos (normalized-credit-memos)}]
    (testing "lookahead window too short excludes 3-day-later credit memo"
      (is (empty? (cm-pattern/post-period-credit-memo-findings
                   input {:period-end "2026-11-30" :lookahead-days 2}))))
    (testing "invoice window too short excludes 3-day-before period-end invoice"
      (is (empty? (cm-pattern/post-period-credit-memo-findings
                   input {:period-end "2026-11-30" :invoice-window-days 2}))))
    (testing "min amount excludes smaller credit memo"
      (is (empty? (cm-pattern/post-period-credit-memo-findings
                   input {:period-end "2026-11-30" :min-amount 1000M}))))))

(deftest non-positive-credit-memo-total-is-not-flagged
  (let [input {:invoices (normalized-invoices)}]
    (doseq [total [0M -500M]]
      (testing (str "credit memo total " total)
        (is (empty?
             (cm-pattern/post-period-credit-memo-findings
              (assoc input :credit-memos
                     (mapv #(assoc % :credit-memo/total total)
                           (normalized-credit-memos)))
              {:period-end "2026-11-30"})))))))

(deftest pattern-validates-inputs
  (let [input {:invoices (normalized-invoices)
               :credit-memos (normalized-credit-memos)}]
    (is (thrown? clojure.lang.ExceptionInfo
                 (cm-pattern/post-period-credit-memo-findings input {})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cm-pattern/post-period-credit-memo-findings
                  input {:period-end "2026-11-30" :lookahead-days -1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cm-pattern/post-period-credit-memo-findings
                  input {:period-end "2026-11-30" :invoice-window-days -1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (cm-pattern/post-period-credit-memo-findings
                  (update input :credit-memos
                          #(mapv (fn [cm] (dissoc cm :credit-memo/evidence-ref)) %))
                  {:period-end "2026-11-30"})))))
