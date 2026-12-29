(ns fact-contract.accounting.roll-forward
  "Cash roll-forward claims for one side of a proof-of-cash period.

  For a period scope, a side has opening balance, deposits, withdrawals, and a
  reported closing balance. The operation builds:
  - a computed closing claim node: opening + deposits - withdrawals;
  - a compared claim node asserting the reported closing equals the computed
    closing.

  The accounting rule :accounting/roll-forward is registered as an
  evaluate-rule method so core.check can execute it without importing
  accounting semantics into the core."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.scope :as scope]))

(def rule-version "rule-v1")

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- ensure-valid-node!
  [node label]
  (when-not (s/valid? ::claim/claim-node node)
    (invalid! (str "Invalid " label)
              {:spec ::claim/claim-node
               :value node
               :explain (s/explain-data ::claim/claim-node node)}))
  node)

(defn- ensure-period-scope!
  [period-scope]
  (when-not (s/valid? ::scope/scope period-scope)
    (invalid! "Invalid roll-forward scope"
              {:spec ::scope/scope
               :value period-scope
               :explain (s/explain-data ::scope/scope period-scope)}))
  (when-not (and (contains? period-scope :scope/from)
                 (contains? period-scope :scope/to))
    (invalid! "Roll-forward requires a period scope with :scope/from and :scope/to"
              {:scope period-scope}))
  period-scope)

(defn- ensure-compatible-scope!
  [period-scope node label]
  (let [node-scope (get-in node [:claim-node/claim :claim/scope])]
    (when-not (scope/compatible? period-scope node-scope)
      (invalid! (str label " scope is not compatible with roll-forward scope")
                {:expected period-scope
                 :actual node-scope
                 :mismatches (scope/mismatches period-scope node-scope)})))
  node)

(defn- node-value
  [node label]
  (let [v (get-in node [:claim-node/claim :claim/value])]
    (when-not (number? v)
      (invalid! (str label " amount must be numeric") {:value v}))
    v))

(defn- component-nodes
  [period-scope opening deposits withdrawals closing]
  (ensure-valid-node! opening "opening claim node")
  (ensure-compatible-scope! period-scope opening "opening")
  (let [deposits (vec deposits)
        withdrawals (vec withdrawals)]
    (doseq [d deposits]
      (ensure-valid-node! d "deposit claim node")
      (ensure-compatible-scope! period-scope d "deposit"))
    (doseq [w withdrawals]
      (ensure-valid-node! w "withdrawal claim node")
      (ensure-compatible-scope! period-scope w "withdrawal"))
    (ensure-valid-node! closing "closing claim node")
    (ensure-compatible-scope! period-scope closing "closing")
    {:opening opening
     :deposits deposits
     :withdrawals withdrawals
     :closing closing}))

(defn- sum-values
  [nodes]
  (reduce + 0M (map #(node-value % "Roll-forward component") nodes)))

(defn- generated-claim
  [id label value scope]
  (claim/claim
   {:id id
    :label label
    :value value
    :owner :fact-contract-system
    :assertion :accuracy
    :scope scope
    :provenance :accounting-roll-forward
    :version "roll-forward-v1"}))

;; ==========
;; Rule evaluators

(defmethod check/evaluate-rule [:composed :accounting/roll-forward "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        children (vec (get-in node [:claim-node/basis :basis/children]))
        withdrawal-count (get-in rule [:rule/params :withdrawal-count] 0)]
    (cond
      (not (and (int? withdrawal-count)
                (<= 0 withdrawal-count (count (rest children)))))
      (check/unknown-result node rule :invalid-rule-params)

      (empty? children)
      (check/unknown-result node rule :missing-children)

      :else
      (let [opening (first children)
            movements (vec (rest children))
            split-at (- (count movements) withdrawal-count)
            deposits (subvec movements 0 split-at)
            withdrawals (subvec movements split-at)
            values (map #(get-in % [:claim-node/claim :claim/value])
                        (concat [opening] deposits withdrawals))
            actual (get-in node [:claim-node/claim :claim/value])]
        (cond
          (not-every? number? values)
          (check/unknown-result node rule :non-numeric-roll-forward-value)

          (not (number? actual))
          (check/unknown-result node rule :non-numeric-claim-value)

          :else
          (let [expected (+ (node-value opening "opening")
                            (sum-values deposits)
                            (- (sum-values withdrawals)))]
            (if (== expected actual)
              (check/passed-result node rule)
              (check/failing-result
               node
               rule
               :mismatch
               (str "Closing balance " actual
                    " does not equal opening plus deposits minus withdrawals ("
                    expected ").")
               "Why does the closing balance not equal opening plus deposits minus withdrawals?"
               {:expected expected
                :actual actual
                :difference (- actual expected)}))))))))

(defmethod check/evaluate-rule [:compared :accounting/roll-forward "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        basis (:claim-node/basis node)
        computed-value (get-in basis [:basis/left :claim-node/claim :claim/value])
        reported-value (get-in basis [:basis/right :claim-node/claim :claim/value])]
    (cond
      (not (number? computed-value))
      (check/unknown-result node rule :non-numeric-computed-value)

      (not (number? reported-value))
      (check/unknown-result node rule :non-numeric-reported-value)

      :else
      (if (== computed-value reported-value)
        (check/passed-result node rule)
        (check/failing-result
         node
         rule
         :mismatch
         (str "Reported closing balance " reported-value
              " does not equal computed closing balance " computed-value ".")
         "Why does the reported closing balance differ from the roll-forward?"
         {:expected computed-value
          :actual reported-value
          :difference (- reported-value computed-value)})))))

;; ==========
;; Public operation

(defn roll-forward
  "Build a cash roll-forward result for one side.

  Input keys:
    :id          string prefix for generated claim ids
    :scope       period scope (from/to, currency)
    :opening     ClaimNode
    :deposits    vector of ClaimNode (positive amounts)
    :withdrawals vector of ClaimNode (positive amounts)
    :closing     ClaimNode (reported closing balance)

  Returns a map with :roll-forward/computed, :roll-forward/claim, and
  :roll-forward/check-report. The computed claim is a composed node;
  :roll-forward/claim compares reported closing to computed closing."
  [{:keys [id scope opening deposits withdrawals closing]}]
  (when-not (and (string? id) (not-empty id))
    (invalid! "Roll-forward id must be a non-empty string" {:id id}))
  (let [period-scope (ensure-period-scope! scope)
        {:keys [opening deposits withdrawals closing]}
        (component-nodes period-scope opening deposits withdrawals closing)
        _ (doseq [[label nodes] [["deposits" deposits] ["withdrawals" withdrawals]]]
            (doseq [node nodes]
              (node-value node label)))
        _ (node-value opening "opening")
        _ (node-value closing "closing")
        computed-value (+ (node-value opening "opening")
                          (reduce + 0M (map #(node-value % "deposit") deposits))
                          (- (reduce + 0M (map #(node-value % "withdrawal") withdrawals))))
        computed-claim (generated-claim
                        (str id "/computed-closing")
                        "Computed closing"
                        computed-value
                        period-scope)
        composed-rule (claim/rule
                       {:id :accounting/roll-forward
                        :version rule-version
                        :params {:withdrawal-count (count withdrawals)}})
        computed-node (claim/composed-node
                       computed-claim
                       composed-rule
                       (vec (concat [opening] deposits withdrawals)))
        comparison-claim (generated-claim
                          (str id "/closing-reconciliation")
                          "Reported closing equals computed closing"
                          0M
                          period-scope)
        comparison-rule (claim/rule
                         {:id :accounting/roll-forward
                          :version rule-version})
        comparison-node (claim/compared-node
                         comparison-claim
                         comparison-rule
                         computed-node
                         closing)]
    {:roll-forward/id id
     :roll-forward/scope period-scope
     :roll-forward/opening opening
     :roll-forward/deposits deposits
     :roll-forward/withdrawals withdrawals
     :roll-forward/closing closing
     :roll-forward/computed computed-node
     :roll-forward/claim comparison-node
     :roll-forward/check-report (check/check-tree comparison-node)}))
