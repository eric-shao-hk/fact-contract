(ns fact-contract.accounting.proof-of-cash
  "Proof-of-cash operation over period-scoped book and bank cash claims.

  It composes two accounting operations:
  - each side must roll forward: opening + deposits - withdrawals = closing;
  - book closing, adjusted by signed reconciling items, must equal bank
    closing.

  Reconciling items are explicit ClaimNodes with an :add or :subtract effect,
  so timing differences and unrecorded items keep their evidence paths. A
  difference produces a finding candidate, never a silent adjustment."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.accounting.roll-forward :as roll-forward]
   [fact-contract.core.check :as check]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.scope :as scope]))

(def proof-of-cash-version "proof-of-cash-v1")
(def rule-version "rule-v1")

(def effect-set #{:add :subtract})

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

(defn- ensure-valid-scope!
  [period-scope]
  (when-not (s/valid? ::scope/scope period-scope)
    (invalid! "Invalid proof-of-cash scope"
              {:spec ::scope/scope
               :value period-scope
               :explain (s/explain-data ::scope/scope period-scope)}))
  (when-not (and (contains? period-scope :scope/from)
                 (contains? period-scope :scope/to))
    (invalid! "Proof-of-cash requires a period scope with :scope/from and :scope/to"
              {:scope period-scope}))
  period-scope)

(defn- node-value
  [node label]
  (let [v (get-in node [:claim-node/claim :claim/value])]
    (when-not (number? v)
      (invalid! (str label " amount must be numeric") {:value v}))
    v))

(defn- validate-reconciling-item!
  [period-scope {:keys [reconciling-item/type reconciling-item/effect
                        reconciling-item/claim] :as item}]
  (when-not (keyword? type)
    (invalid! "Reconciling item type must be a keyword" {:item item}))
  (when-not (contains? effect-set effect)
    (invalid! "Reconciling item effect must be :add or :subtract" {:item item}))
  (ensure-valid-node! claim "reconciling item claim")
  (let [claim-scope (get-in claim [:claim-node/claim :claim/scope])]
    (when-not (scope/compatible? period-scope claim-scope)
      (invalid! "Reconciling item scope does not match proof-of-cash scope"
                {:expected period-scope
                 :actual claim-scope
                 :mismatches (scope/mismatches period-scope claim-scope)})))
  (when (neg? (node-value claim "Reconciling item"))
    (invalid! "Reconciling item amount must be non-negative"
              {:value (node-value claim "Reconciling item")}))
  item)

(defn- generated-claim
  [id label value scope provenance]
  (claim/claim
   {:id id
    :label label
    :value value
    :owner :fact-contract-system
    :assertion :accuracy
    :scope scope
    :provenance provenance
    :version proof-of-cash-version}))

;; ==========
;; Rule evaluators

(defmethod check/evaluate-rule [:composed :accounting/reconciling-items "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        children (vec (get-in node [:claim-node/basis :basis/children]))
        effects (get-in rule [:rule/params :effects])
        actual (get-in node [:claim-node/claim :claim/value])]
    (cond
      (not (and (vector? effects)
                (= (count effects) (count children))
                (every? effect-set effects)))
      (check/unknown-result node rule :invalid-rule-params)

      :else
      (let [values (mapv #(get-in % [:claim-node/claim :claim/value]) children)]
        (cond
          (not-every? number? values)
          (check/unknown-result node rule :non-numeric-reconciling-item)

          (not (number? actual))
          (check/unknown-result node rule :non-numeric-claim-value)

          :else
          (let [expected (reduce
                          (fn [total [effect value]]
                            (case effect
                              :add (+ total value)
                              :subtract (- total value)))
                          0M
                          (map vector effects values))]
            (if (== expected actual)
              (check/passed-result node rule)
              (check/failing-result
               node
               rule
               :mismatch
               (str "Net reconciling adjustments " actual
                    " do not equal signed item total " expected ".")
               "Why do the net reconciling adjustments differ from the signed item total?"
               {:expected expected
                :actual actual
                :difference (- actual expected)}))))))))

(defmethod check/evaluate-rule [:compared :accounting/proof-of-cash "rule-v1"]
  [node]
  (let [rule (get-in node [:claim-node/basis :basis/rule])
        basis (:claim-node/basis node)
        adjusted-book-value (get-in basis [:basis/left :claim-node/claim :claim/value])
        bank-value (get-in basis [:basis/right :claim-node/claim :claim/value])]
    (cond
      (not (number? adjusted-book-value))
      (check/unknown-result node rule :non-numeric-adjusted-book-value)

      (not (number? bank-value))
      (check/unknown-result node rule :non-numeric-bank-value)

      :else
      (if (== adjusted-book-value bank-value)
        (check/passed-result node rule)
        (check/failing-result
         node
         rule
         :mismatch
         (str "Adjusted book cash " adjusted-book-value
              " does not equal bank closing " bank-value ".")
         "Why does adjusted book cash differ from the bank statement closing balance?"
         {:expected adjusted-book-value
          :actual bank-value
          :difference (- bank-value adjusted-book-value)})))))

;; ==========
;; Public operation

(defn- report-outcome
  [reports]
  (let [outcomes (map :check-report/outcome reports)]
    (cond
      (some #{:failed} outcomes) :failed
      (some #{:unknown :no-checks} outcomes) :unknown
      :else :passed)))

(defn proof-of-cash
  "Build a proof-of-cash result for a period.

  Input:
    :id               string prefix for generated claim ids
    :scope            period scope (:scope/from and :scope/to)
    :book             side inputs for roll-forward
    :bank             side inputs for roll-forward
    :reconciling-items vector of {:reconciling-item/type keyword,
                                  :reconciling-item/effect :add/:subtract,
                                  :reconciling-item/claim ClaimNode}

  Returns a map containing both side roll-forward results, the net adjustment
  claim (when reconciling items exist), the bridge comparison claim, the bridge
  check report, and an overall :proof-of-cash/outcome."
  [{:keys [id scope book bank reconciling-items]}]
  (when-not (and (string? id) (not-empty id))
    (invalid! "Proof-of-cash id must be a non-empty string" {:id id}))
  (let [period-scope (ensure-valid-scope! scope)
        items (vec reconciling-items)
        _ (doseq [item items]
            (validate-reconciling-item! period-scope item))
        book-result (roll-forward/roll-forward
                     (assoc book :id (str id "/book") :scope period-scope))
        bank-result (roll-forward/roll-forward
                     (assoc bank :id (str id "/bank") :scope period-scope))
        book-closing (:roll-forward/closing book-result)
        bank-closing (:roll-forward/closing bank-result)
        effects (mapv :reconciling-item/effect items)
        item-claims (mapv :reconciling-item/claim items)
        adjustments-node
        (when (seq items)
          (let [signed-total (reduce
                              (fn [total [effect item]]
                                (let [v (get-in item [:claim-node/claim :claim/value])]
                                  (case effect
                                    :add (+ total v)
                                    :subtract (- total v))))
                              0M
                              (map vector effects item-claims))
                rule (claim/rule {:id :accounting/reconciling-items
                                  :version rule-version
                                  :params {:effects effects}})]
            (claim/composed-node
             (generated-claim
              (str id "/reconciling-adjustments")
              "Net reconciling adjustments"
              signed-total
              period-scope
              :accounting-proof-of-cash)
             rule
             item-claims)))
        net-adjustment (if adjustments-node
                         (get-in adjustments-node [:claim-node/claim :claim/value])
                         0M)
        adjusted-book-value (+ (node-value book-closing "Book closing")
                               net-adjustment)
        adjusted-book-node
        (if adjustments-node
          (let [computed-claim (generated-claim
                                (str id "/adjusted-book-closing")
                                "Book closing adjusted to bank basis"
                                adjusted-book-value
                                period-scope
                                :accounting-proof-of-cash)]
            (claim/composed-node
             computed-claim
             (claim/rule {:id :composition/sum :version "rule-v1"})
             [book-closing adjustments-node]))
          book-closing)
        bridge-claim (generated-claim
                      (str id "/reconciliation-bridge")
                      "Adjusted book cash equals bank closing"
                      0M
                      period-scope
                      :accounting-proof-of-cash)
        bridge-node (claim/compared-node
                     bridge-claim
                     (claim/rule {:id :accounting/proof-of-cash
                                  :version rule-version})
                     adjusted-book-node
                     bank-closing)
        bridge-report (check/check-tree bridge-node)
        outcome (report-outcome [(:roll-forward/check-report book-result)
                                 (:roll-forward/check-report bank-result)
                                 bridge-report])]
    {:proof-of-cash/id id
     :proof-of-cash/scope period-scope
     :proof-of-cash/book book-result
     :proof-of-cash/bank bank-result
     :proof-of-cash/reconciling-items items
     :proof-of-cash/adjustments adjustments-node
     :proof-of-cash/bridge bridge-node
     :proof-of-cash/bridge-report bridge-report
     :proof-of-cash/outcome outcome}))
