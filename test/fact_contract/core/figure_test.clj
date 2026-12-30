(ns fact-contract.core.figure-test
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check.clojure-test :refer [defspec]]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fact-contract.core.figure :as figure]
   [fact-contract.core.fixtures :as fx]))

(def scope
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Revenue"
   :scope/from "2026-11-01"
   :scope/to "2026-11-30"
   :scope/currency :USD})

(defn- entry
  ([id amount] (entry id amount true))
  ([id amount evidenced?]
   (cond-> {:entry/id id
            :entry/amount amount}
     evidenced? (assoc :entry/evidence-ref (fx/ev-ref "ledger" id)))))

(defn- input
  [entries]
  {:figure/id "demo-revenue"
   :figure/label "Revenue"
   :figure/scope scope
   :figure/contributions entries})

(deftest stated-figure-sums-all-contributions
  (let [result (figure/figure
                (input [(entry "inv-1" 1000M)
                        (entry "inv-2" 2500.50M)]))]
    (is (s/valid? ::figure/figure result))
    (is (figure/stated? result))
    (is (= 3500.50M (:figure/amount result)))
    (is (= 2 (:figure/entries result)))
    (is (= #{(:evidence/content-hash (:entry/evidence-ref (entry "inv-1" 1M)))
             (:evidence/content-hash (:entry/evidence-ref (entry "inv-2" 1M)))}
           (:figure/evidence-version result)))))

(deftest refused-figure-withholds-amount-and-names-missing-entries
  (let [result (figure/figure
                (input [(entry "inv-1" 1000M)
                        (entry "inv-2" 2500M false)
                        (entry "inv-3" 500M false)]))]
    (is (s/valid? ::figure/figure result))
    (is (figure/refused? result))
    (is (= :refused (:figure/status result)))
    (is (= :no-provenance (:figure/reason result)))
    (is (= 3 (:figure/of result)))
    (is (= ["inv-2" "inv-3"] (:figure/missing-entry-ids result)))
    (is (not (contains? result :figure/amount)))
    (is (re-find #"inv-2, inv-3" (:figure/message result)))))

(deftest empty-figure-refuses-instead-of-zero
  (let [result (figure/figure (input []))]
    (is (figure/refused? result))
    (is (s/valid? ::figure/figure result))
    (is (= :no-entries (:figure/reason result)))
    (is (= 0 (:figure/of result)))
    (is (= [] (:figure/missing-entry-ids result)))
    (is (not (contains? result :figure/amount)))))

(deftest invalid-states-are-rejected-by-spec-and-constructors
  (let [stated (figure/figure (input [(entry "inv-1" 1000M)]))
        refused (figure/figure (input [(entry "inv-1" 1000M false)]))]
    (testing "a refused figure cannot carry an amount"
      (is (not (s/valid? ::figure/refused-figure
                         (assoc refused :figure/amount 1000M))))
      (is (not (s/valid? ::figure/figure
                         (assoc refused :figure/amount 1000M))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (figure/refused-figure (assoc refused :figure/amount 1M)))))
    (testing "a stated figure cannot carry refused fields"
      (is (not (s/valid? ::figure/stated-figure
                         (assoc stated :figure/missing-entry-ids []))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (figure/stated-figure
                    (assoc stated :figure/missing-entry-ids [])))))))

(deftest malformed-entries-and-duplicate-ids-fail-loudly
  (is (thrown? clojure.lang.ExceptionInfo
               (figure/figure (input [(entry "inv-1" 1M)
                                      (entry "inv-1" 2M)]))))
  (is (thrown? clojure.lang.ExceptionInfo
               (figure/figure (input [{:entry/id "inv-1" :entry/amount "12"}]))))
  (is (thrown? clojure.lang.ExceptionInfo
               (figure/figure
                (input [(assoc (entry "inv-1" 1M)
                               :entry/evidence-ref {:evidence/source :ledger})]))))
  (is (thrown? clojure.lang.ExceptionInfo
               (figure/figure (assoc (input []) :figure/scope {})))))

(def gen-amount
  (gen/fmap bigdec (gen/choose -1000000 1000000)))

(defspec every-entry-either-contributes-or-refuses 80
  (prop/for-all
   [amounts (gen/vector gen-amount 0 12)
    missing-index (gen/elements (range -1 13))]
   (let [entries (mapv (fn [idx amount]
                         (entry (str "e-" idx) amount
                                (not= idx missing-index)))
                       (range) amounts)
         result (figure/figure (input entries))
         missing-index-in-range? (and (>= missing-index 0)
                                      (< missing-index (count amounts)))]
     (if missing-index-in-range?
       (and (figure/refused? result)
            (s/valid? ::figure/figure result)
            (not (contains? result :figure/amount))
            (= (count amounts) (:figure/of result))
            (= [(str "e-" missing-index)]
               (:figure/missing-entry-ids result)))
       (if (seq amounts)
         (and (figure/stated? result)
              (s/valid? ::figure/figure result)
              (= (count amounts) (:figure/entries result))
              (== (reduce + 0M (map bigdec amounts))
                  (:figure/amount result)))
         (and (figure/refused? result)
              (= :no-entries (:figure/reason result))))))))
