(ns fact-contract.core.check
  "Rule-check operations over claim nodes.

  A ClaimNode carries the rule it claims to satisfy. This namespace executes a
  rule evaluator and returns an explicit CheckResult. Structural support is a
  different layer and lives in fact-contract.core.drill; a passed rule check
  still does not mean real-world verification.

  Built-in evaluators cover the generic arithmetic rules used by the claim
  core: :composition/sum for composed nodes and :comparison/difference for
  compared nodes. Accounting-specific rules can be added as methods without
  changing the claim semantics."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]
   [fact-contract.core.scope :as scope]))

;; ==========
;; Check result specs

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

(s/def :check/rule ::claim/rule)
(s/def :check/outcome #{:passed :failed :unknown})
(s/def :check/claim-id (s/and string? not-empty))
(s/def :check/claim-version (s/and string? not-empty))
(s/def :check/evidence-version (s/coll-of (s/and string? not-empty) :kind set?))
(s/def :check/findings (s/coll-of ::claim/finding :kind vector? :min-count 1))
(s/def :check/reason keyword?)

(s/def ::passed-result
  (s/and (s/keys :req [:check/rule
                       :check/outcome
                       :check/claim-id
                       :check/claim-version
                       :check/evidence-version])
         (fn [m] (= :passed (:check/outcome m)))
         (exact-keys? #{:check/rule
                        :check/outcome
                        :check/claim-id
                        :check/claim-version
                        :check/evidence-version})))

(s/def ::failed-result
  (s/and (s/keys :req [:check/rule
                       :check/outcome
                       :check/claim-id
                       :check/claim-version
                       :check/evidence-version
                       :check/findings])
         (fn [m] (= :failed (:check/outcome m)))
         (exact-keys? #{:check/rule
                        :check/outcome
                        :check/claim-id
                        :check/claim-version
                        :check/evidence-version
                        :check/findings})))

(s/def ::unknown-result
  (s/and (s/keys :req [:check/rule
                       :check/outcome
                       :check/claim-id
                       :check/claim-version
                       :check/evidence-version
                       :check/reason])
         (fn [m] (= :unknown (:check/outcome m)))
         (exact-keys? #{:check/rule
                        :check/outcome
                        :check/claim-id
                        :check/claim-version
                        :check/evidence-version
                        :check/reason})))

(s/def ::check-result
  (s/or :passed ::passed-result
        :failed ::failed-result
        :unknown ::unknown-result))

(s/def :check-report/claim-id (s/and string? not-empty))
(s/def :check-report/claim-version (s/and string? not-empty))
(s/def :check-report/evidence-version
  (s/coll-of (s/and string? not-empty) :kind set?))
(s/def :check-report/outcome #{:passed :failed :unknown :no-checks})
(s/def :check-report/results (s/coll-of ::check-result :kind vector?))

(s/def ::check-report
  (s/and (s/keys :req [:check-report/claim-id
                       :check-report/claim-version
                       :check-report/evidence-version
                       :check-report/outcome
                       :check-report/results])
         (exact-keys? #{:check-report/claim-id
                        :check-report/claim-version
                        :check-report/evidence-version
                        :check-report/outcome
                        :check-report/results})))

;; ==========
;; Boundary validation

(defn- ensure-valid-node!
  [node]
  (when-not (s/valid? ::claim/claim-node node)
    (throw (ex-info "Invalid claim node"
                    {:spec ::claim/claim-node
                     :value node
                     :explain (s/explain-data ::claim/claim-node node)})))
  node)

(defn- ensure-result!
  [result]
  (when-not (s/valid? ::check-result result)
    (throw (ex-info "Invalid check result"
                    {:spec ::check-result
                     :value result
                     :explain (s/explain-data ::check-result result)})))
  result)

(defn- ensure-report!
  [report]
  (when-not (s/valid? ::check-report report)
    (throw (ex-info "Invalid check report"
                    {:spec ::check-report
                     :value report
                     :explain (s/explain-data ::check-report report)})))
  report)

;; ==========
;; Rule evaluator API

(defn- result-base
  [node rule]
  (let [claim (:claim-node/claim node)]
    {:check/rule rule
     :check/claim-id (:claim/id claim)
     :check/claim-version (:claim/version claim)
     :check/evidence-version (drill/evidence-hashes node)}))

(defn passed-result
  "Rule evaluator API: build a passed CheckResult bound to node and rule."
  [node rule]
  (ensure-result! (assoc (result-base node rule)
                         :check/outcome :passed)))

(defn failed-result
  "Rule evaluator API: build a failed CheckResult with findings bound to node
  and rule."
  [node rule findings]
  (ensure-result! (assoc (result-base node rule)
                         :check/outcome :failed
                         :check/findings (vec findings))))

(defn unknown-result
  "Rule evaluator API: build an unknown CheckResult bound to node and rule."
  [node rule reason]
  (ensure-result! (assoc (result-base node rule)
                         :check/outcome :unknown
                         :check/reason reason)))

;; ==========
;; Rule evaluation

(defmulti evaluate-rule
  "Evaluate the rule attached to a composed or compared claim node.

  Dispatches on [basis-kind rule-id rule-version]. Evaluators return a
  CheckResult. Missing evaluators return an :unknown result rather than
  pretending the rule passed."
  (fn [node]
    (let [basis (:claim-node/basis node)
          rule (:basis/rule basis)]
      [(:basis/kind basis)
       (:rule/id rule)
       (:rule/version rule)])))

(defmethod evaluate-rule :default
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])]
    (unknown-result node rule :missing-rule-evaluator)))

(defn- finding-id
  [node rule type]
  (str (get-in node [:claim-node/claim :claim/id])
       "|" (:rule/id rule)
       "|" (:rule/version rule)
       "|" (name type)))

(defn failing-result
  "Rule evaluator API: build a failed CheckResult with one finding carrying
  rule, question, evidence refs, and optional structured details. If the node
  has no terminal evidence refs, return :unknown :missing-evidence-refs."
  [node rule type message question details]
  (let [evidence-refs (drill/evidence-refs node)]
    (if (seq evidence-refs)
      (failed-result node
                     rule
                     [(claim/finding
                       (merge {:id (finding-id node rule type)
                               :type type
                               :message message
                               :rule rule
                               :question question
                               :evidence-refs evidence-refs}
                              details))])
      (unknown-result node rule :missing-evidence-refs))))

(defmethod evaluate-rule [:composed :composition/sum "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        children (get-in node [:claim-node/basis :basis/children])
        values (mapv #(get-in % [:claim-node/claim :claim/value]) children)
        actual (get-in node [:claim-node/claim :claim/value])]
    (cond
      (not-every? number? values) (unknown-result node rule :non-numeric-child-value)
      (not (number? actual)) (unknown-result node rule :non-numeric-claim-value)
      :else
      (let [expected (apply + values)]
        (if (== expected actual)
          (passed-result node rule)
          (failing-result
           node
           rule
           :mismatch
           (str "Claim value " actual
                " does not equal composed value " expected ".")
           "Why does the reported value differ from the value composed from its children?"
           {:expected expected
            :actual actual
            :difference (- actual expected)}))))))

(defmethod evaluate-rule [:compared :comparison/difference "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        basis (:claim-node/basis node)
        left-value (get-in basis [:basis/left :claim-node/claim :claim/value])
        right-value (get-in basis [:basis/right :claim-node/claim :claim/value])
        actual (get-in node [:claim-node/claim :claim/value])]
    (cond
      (not (number? left-value)) (unknown-result node rule :non-numeric-left-value)
      (not (number? right-value)) (unknown-result node rule :non-numeric-right-value)
      (not (number? actual)) (unknown-result node rule :non-numeric-claim-value)
      :else
      (let [expected (- left-value right-value)]
        (if (== expected actual)
          (passed-result node rule)
          (failing-result
           node
           rule
           :mismatch
           (str "Claim value " actual
                " does not equal left minus right (" expected ").")
           "Why does the reported difference differ from left minus right?"
           {:expected expected
            :actual actual
            :difference (- actual expected)}))))))

;; ==========
;; Public check operation

(defn- child-nodes
  [node]
  (let [basis (:claim-node/basis node)]
    (case (:basis/kind basis)
      :composed (:basis/children basis)
      :compared [(:basis/left basis) (:basis/right basis)]
      [])))

(defn- children-scope-compatible?
  [node]
  (let [parent-scope (get-in node [:claim-node/claim :claim/scope])]
    (every? #(scope/compatible?
              parent-scope
              (get-in % [:claim-node/claim :claim/scope]))
            (child-nodes node))))

(defn checkable?
  "Return true when the node carries a rule that can be checked. Only composed
  and compared nodes carry rules."
  [node]
  (contains? #{:composed :compared} (claim/basis-kind node)))

(defn check
  "Execute the rule attached to a composed or compared claim node and return a
  CheckResult.

  This checks only the node's own rule. It does not recursively check
  descendants, and a passed check does not mean the claim is externally
  corroborated or free of fraud."
  [node]
  (ensure-valid-node! node)
  (when-not (checkable? node)
    (throw (ex-info "Claim node has no rule to check"
                    {:basis-kind (claim/basis-kind node)})))
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        structural-status (drill/status node)]
    (cond
      (not= :supported structural-status)
      (unknown-result node
                      rule
                      (if (= :exception structural-status)
                        :child-exception
                        :child-unknown))

      (not (children-scope-compatible? node))
      (unknown-result node rule :scope-mismatch)

      :else
      (evaluate-rule node))))

(defn passed?
  [result]
  (= :passed (:check/outcome result)))

(defn failed?
  [result]
  (= :failed (:check/outcome result)))

(defn unknown?
  [result]
  (= :unknown (:check/outcome result)))

(defn- report-outcome
  [results]
  (cond
    (empty? results) :no-checks
    (some failed? results) :failed
    (some unknown? results) :unknown
    :else :passed))

(defn check-tree
  "Run local rule checks across all rule-bearing nodes in a claim tree and
  return a CheckReport.

  A parent check passing does not hide a child check failure: the report
  outcome is :failed if any result failed, :unknown if any result is unknown,
  :passed if every check passed, or :no-checks when the tree has no rule-bearing
  nodes."
  [node]
  (ensure-valid-node! node)
  (letfn [(collect [n]
            (vec (concat (when (checkable? n) [(check n)])
                         (mapcat collect (child-nodes n)))))]
    (let [results (collect node)
          claim (:claim-node/claim node)
          report {:check-report/claim-id (:claim/id claim)
                  :check-report/claim-version (:claim/version claim)
                  :check-report/evidence-version (drill/evidence-hashes node)
                  :check-report/outcome (report-outcome results)
                  :check-report/results results}]
      (ensure-report! report))))
