(ns fact-contract.core.fixtures
  (:require [fact-contract.core.claim :as claim]))

(def scope
  {:scope/entity "sandbox"
   :scope/statement :balance-sheet
   :scope/figure "Cash"
   :scope/as-of "2026-11-30"})

(defn make-claim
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

(defn ev-ref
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

(def difference-rule
  (claim/rule {:id :comparison/difference
               :version "rule-v1"}))

(def finding
  (claim/finding
   {:id "finding-gl-1"
    :type :mismatch
    :message "GL total does not match reported figure"
    :rule rule
    :question "Why does the GL total not match the reported figure?"
    :evidence-refs [(ev-ref "gl-1")]}))
