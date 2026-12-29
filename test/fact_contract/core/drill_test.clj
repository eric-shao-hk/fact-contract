(ns fact-contract.core.drill-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]))

(def scope
  {:entity "sandbox"
   :statement :balance-sheet
   :figure "Cash"
   :as-of "2026-11-30"})

(defn- make-claim
  ([id value] (make-claim id value scope :recorded-composition))
  ([id value scope] (make-claim id value scope :recorded-composition))
  ([id value scope assertion]
   (claim/claim
    {:id id
     :label id
     :value value
     :owner :management
     :assertion assertion
     :scope scope
     :provenance :management-report
     :version "2026-11"})))

(defn- ev-ref
  ([record-id] (ev-ref "fixture" record-id :internal))
  ([source record-id] (ev-ref source record-id :internal))
  ([source record-id source-tier]
   (claim/evidence-ref
    {:source (keyword source)
     :source-tier source-tier
     :record-type :source-record
     :record-id record-id
     :captured-at "2026-12-29T00:00:00Z"
     :content-hash (str "hash-" record-id)})))

(def rule
  (claim/rule {:id :composition/sum
               :version "rule-v1"}))

(def finding
  (claim/finding {:type :mismatch
                  :message "GL total does not match reported figure"
                  :evidence-refs [(ev-ref "gl-1")]}))

(deftest evidenced-node-is-supported
  (let [n (claim/evidenced-node (make-claim "cash" 2901.00M) [(ev-ref "cash-line")])]
    (is (= :supported (drill/status n)))
    (is (drill/supported? n))
    (is (= 1 (count (drill/evidence-refs n))))))

(deftest composed-node-propagates-status-and-collects-evidence
  (let [a (claim/evidenced-node (make-claim "checking" 2101.00M) [(ev-ref "checking-gl")])
        b (claim/evidenced-node (make-claim "savings" 800.00M) [(ev-ref "savings-gl")])
        n (claim/composed-node (make-claim "cash" 2901.00M) rule [a b])]
    (is (= :supported (drill/status n)))
    (is (= #{"checking-gl" "savings-gl"}
           (set (map :evidence/record-id (drill/evidence-refs n)))))))

(deftest composed-node-with-unknown-child-is-unknown
  (let [a (claim/unknown-node (make-claim "missing" nil) :missing-evidence)
        b (claim/evidenced-node (make-claim "known" 10M) [(ev-ref "gl-2")])
        n (claim/composed-node (make-claim "total" 10M) rule [a b])]
    (is (= :unknown (drill/status n)))
    (is (not (drill/supported? n)))))

(deftest composed-node-with-exception-child-is-exception
  (let [a (claim/exception-node (make-claim "bad" 10M) finding)
        b (claim/evidenced-node (make-claim "known" 10M) [(ev-ref "gl-2")])
        n (claim/composed-node (make-claim "total" 20M) rule [a b])]
    (is (= :exception (drill/status n)))
    (is (= :exception (claim/basis-kind a)))))

(deftest compared-node-status-and-evidence
  (let [ledger (claim/evidenced-node (make-claim "ledger-cash" 2901.00M) [(ev-ref "ledger-35")])
        bank (claim/evidenced-node (make-claim "bank-cash" 2901.00M) [(ev-ref "bank-acct")])
        n (claim/compared-node (make-claim "proof-of-cash" 0M) rule ledger bank)]
    (is (= :supported (drill/status n)))
    (is (= #{"ledger-35" "bank-acct"}
           (set (map :evidence/record-id (drill/evidence-refs n)))))))

(deftest unknown-and-exception-status-and-evidence
  (let [unknown (claim/unknown-node (make-claim "mapping" nil) :missing-mapping)
        exception (claim/exception-node (make-claim "total" 100M) finding)]
    (is (= :unknown (drill/status unknown)))
    (is (= :exception (drill/status exception)))
    (is (= ["gl-1"] (mapv :evidence/record-id (drill/evidence-refs exception))))))
