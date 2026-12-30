(ns fact-contract.core.claim
  "Vendor-neutral core semantic shapes for claims.

  A Claim is metadata plus an optional value. A Basis explains why a Claim is
  asserted: direct evidence, composition, comparison, a missing-evidence gap,
  or an explicit exception. A ClaimNode pairs a Claim with its Basis and,
  recursively, its child ClaimNodes.

  This namespace contains shapes, specs, and constructors. Read-only traversal
  over claim nodes lives in fact-contract.core.drill; rule execution and
  CheckResult live in fact-contract.core.check. There is no QuickBooks or
  Plaid vocabulary here."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.scope :as scope]))

;; ==========
;; Primitive specs

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

(defn- kind-is?
  [expected-kind]
  (fn [m] (= expected-kind (:basis/kind m))))

;; ==========
;; Claim metadata

(s/def :claim/id (s/and string? not-empty))
(s/def :claim/label (s/and string? not-empty))
(s/def :claim/owner #{:management :fact-contract-system :advisor})

(s/def :claim/assertion
  #{:recorded-composition
    :occurrence
    :existence
    :completeness
    :accuracy
    :valuation
    :cut-off
    :classification
    :rights-and-obligations
    :presentation})

(s/def :claim/scope ::scope/scope)

(s/def :claim/provenance keyword?)
(s/def :claim/version (s/and string? not-empty))

;; A claim value is deliberately open: figures are decimals, but mappings may
;; be sets, keywords or strings. Nil means the claim has no asserted value
;; (typically unknown or exception claims).
(s/def :claim/value any?)

(s/def ::claim
  (s/and (s/keys :req [:claim/id
                       :claim/label
                       :claim/value
                       :claim/owner
                       :claim/assertion
                       :claim/scope
                       :claim/provenance
                       :claim/version])
         (exact-keys? #{:claim/id
                        :claim/label
                        :claim/value
                        :claim/owner
                        :claim/assertion
                        :claim/scope
                        :claim/provenance
                        :claim/version})))

;; ==========
;; Evidence reference

(s/def :evidence/source keyword?)
(s/def :evidence/source-tier #{:internal :external :independent})
(s/def :evidence/record-type keyword?)
(s/def :evidence/record-id (s/and string? not-empty))
(s/def :evidence/locator (s/map-of keyword? some?))
(s/def :evidence/captured-at (s/and string? not-empty))
(s/def :evidence/content-hash (s/and string? not-empty))

(s/def ::evidence-ref
  (s/and (s/keys :req [:evidence/source
                       :evidence/source-tier
                       :evidence/record-type
                       :evidence/record-id
                       :evidence/captured-at
                       :evidence/content-hash]
                 :opt [:evidence/locator])
         (fn [m]
           (every? #(contains? #{:evidence/source
                                 :evidence/source-tier
                                 :evidence/record-type
                                 :evidence/record-id
                                 :evidence/locator
                                 :evidence/captured-at
                                 :evidence/content-hash}
                               %)
                   (keys m)))))

;; ==========
;; Rule and finding

(s/def :rule/id keyword?)
(s/def :rule/version (s/and string? not-empty))
(s/def :rule/params map?)

(s/def ::rule
  (s/and (s/keys :req [:rule/id :rule/version] :opt [:rule/params])
         (fn [m] (every? #{:rule/id :rule/version :rule/params} (keys m)))))

;; Findings have two roles:
;; 1. an exception-node basis finding attached to a claim whose check failed;
;; 2. a standalone forensic finding candidate (for example from a pattern
;;    over transaction records).
;; Standalone findings are not ClaimNodes; they carry their own rule,
;; question, evidence refs, and status and are reviewed at the finding layer.
(s/def :finding/id (s/and string? not-empty))
(s/def :finding/type keyword?)
(s/def :finding/message (s/and string? not-empty))
(s/def :finding/rule ::rule)
(s/def :finding/question (s/and string? not-empty))
(s/def :finding/evidence-refs (s/coll-of ::evidence-ref :kind vector? :min-count 1))
(s/def :finding/status #{:open :answered :dismissed :confirmed})
(s/def :finding/expected any?)
(s/def :finding/actual any?)
(s/def :finding/difference any?)

(s/def ::finding
  (s/and (s/keys :req [:finding/id
                       :finding/type
                       :finding/message
                       :finding/rule
                       :finding/question
                       :finding/evidence-refs
                       :finding/status]
                 :opt [:finding/expected
                       :finding/actual
                       :finding/difference])
         (fn [m]
           (every? #{:finding/id
                     :finding/type
                     :finding/message
                     :finding/rule
                     :finding/question
                     :finding/evidence-refs
                     :finding/status
                     :finding/expected
                     :finding/actual
                     :finding/difference}
                   (keys m)))))

;; ==========
;; Basis (branch-specific fields; no meaningless optional soup)

(s/def :basis/kind #{:evidenced :composed :compared :unknown :exception})
(s/def :basis/evidence-refs (s/coll-of ::evidence-ref :kind vector? :min-count 1))
(s/def :basis/rule ::rule)
(s/def :basis/children (s/coll-of map? :kind vector? :min-count 1))
(s/def :basis/left map?)
(s/def :basis/right map?)
(s/def :basis/reason keyword?)
(s/def :basis/finding ::finding)

(s/def ::evidenced-basis
  (s/and (s/keys :req [:basis/kind :basis/evidence-refs])
         (kind-is? :evidenced)
         (exact-keys? #{:basis/kind :basis/evidence-refs})))

(s/def ::composed-basis
  (s/and (s/keys :req [:basis/kind :basis/rule :basis/children])
         (kind-is? :composed)
         (exact-keys? #{:basis/kind :basis/rule :basis/children})))

(s/def ::compared-basis
  (s/and (s/keys :req [:basis/kind :basis/rule :basis/left :basis/right])
         (kind-is? :compared)
         (exact-keys? #{:basis/kind :basis/rule :basis/left :basis/right})))

(s/def ::unknown-basis
  (s/and (s/keys :req [:basis/kind :basis/reason])
         (kind-is? :unknown)
         (exact-keys? #{:basis/kind :basis/reason})))

(s/def ::exception-basis
  (s/and (s/keys :req [:basis/kind :basis/finding])
         (kind-is? :exception)
         (exact-keys? #{:basis/kind :basis/finding})))

(s/def ::basis
  (s/or :evidenced ::evidenced-basis
        :composed ::composed-basis
        :compared ::compared-basis
        :unknown ::unknown-basis
        :exception ::exception-basis))

;; ==========
;; Claim node

(defn- supported-basis?
  [basis]
  (contains? #{:evidenced :composed :compared} (:basis/kind basis)))

(defn- node-value-consistent?
  [node]
  (or (not (supported-basis? (get-in node [:claim-node/basis])))
      (some? (get-in node [:claim-node/claim :claim/value]))))

(s/def ::claim-node
  (s/and (exact-keys? #{:claim-node/claim :claim-node/basis})
         (fn [node]
           (let [claim (:claim-node/claim node)
                 basis (:claim-node/basis node)]
             (and (s/valid? ::claim claim)
                  (s/valid? ::basis basis)
                  (node-value-consistent? node)
                  (case (:basis/kind basis)
                    :composed (every? #(s/valid? ::claim-node %)
                                      (:basis/children basis))
                    :compared (and (s/valid? ::claim-node (:basis/left basis))
                                   (s/valid? ::claim-node (:basis/right basis)))
                    true))))))

;; ==========
;; Constructors

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- ensure-valid!
  [spec value label]
  (when-not (s/valid? spec value)
    (invalid! (str "Invalid " label)
              {:spec spec
               :value value
               :explain (s/explain-data spec value)}))
  value)

(defn claim
  "Build a claim from :id, :label, :value, :owner, :assertion, :scope,
  :provenance, :version.

  :assertion says what the claim asserts. A reported figure and a claim that
  the represented cash exists are different claims even when they share the
  same number. Value is open (number, set, keyword, string); nil is allowed
  for unknown/exception claims."
  [{:keys [id label value owner assertion scope provenance version]}]
  (ensure-valid!
   ::claim
   {:claim/id id
    :claim/label label
    :claim/value value
    :claim/owner owner
    :claim/assertion assertion
    :claim/scope scope
    :claim/provenance provenance
    :claim/version version}
   "claim"))

(defn evidence-ref
  "Build an evidence reference. :source is open (e.g. :ledger, :bank, :fixture);
  :source-tier records where the evidence comes from (:internal, :external, or
  :independent); :record-type/:record-id identify the source record.
  :captured-at and :content-hash are required snapshot identity so a review or
  check can bind to the evidence version it saw.

  The tier describes provenance, not a universal sufficiency guarantee: a
  ledger row is internal bookkeeping evidence, not proof that an economic event
  occurred."
  [{:keys [source source-tier record-type record-id locator captured-at content-hash]}]
  (let [ref (cond-> {:evidence/source source
                     :evidence/source-tier source-tier
                     :evidence/record-type record-type
                     :evidence/record-id record-id
                     :evidence/captured-at captured-at
                     :evidence/content-hash content-hash}
              (some? locator) (assoc :evidence/locator locator))]
    (ensure-valid! ::evidence-ref ref "evidence-ref")))

(defn rule
  "Build a composition/comparison rule reference."
  [{:keys [id version params]}]
  (ensure-valid!
   ::rule
   (cond-> {:rule/id id :rule/version version}
     (some? params) (assoc :rule/params params))
   "rule"))

(defn finding
  "Build a finding candidate for an exception basis or a failed check.

  A finding must identify the failed rule, ask a question, and preserve at
  least one evidence reference so an advisor can follow the path. :status
  defaults to :open; expected/actual/difference are optional structured
  diagnostics."
  [{:keys [id type message rule question evidence-refs status
           expected actual difference]}]
  (let [finding-map (cond-> {:finding/id id
                             :finding/type type
                             :finding/message message
                             :finding/rule rule
                             :finding/question question
                             :finding/evidence-refs (vec evidence-refs)
                             :finding/status (or status :open)}
                      (some? expected) (assoc :finding/expected expected)
                      (some? actual) (assoc :finding/actual actual)
                      (some? difference) (assoc :finding/difference difference))]
    (ensure-valid! ::finding finding-map "finding")))

(defn- node
  [claim basis]
  (ensure-valid! ::claim-node
                 {:claim-node/claim claim
                  :claim-node/basis basis}
                 "claim node"))

(defn evidenced-node
  "A claim directly supported by one or more cited evidence references within
  its own scope. This is not real-world verification or proof of sufficiency
  for every assertion; the claim's :claim/assertion and evidence tier say what
  kind of support is being asserted."
  [claim evidence-refs]
  (node claim {:basis/kind :evidenced
               :basis/evidence-refs (vec evidence-refs)}))

(defn composed-node
  "A claim composed from child claim nodes by a composition rule."
  [claim rule children]
  (node claim {:basis/kind :composed
               :basis/rule rule
               :basis/children (vec children)}))

(defn compared-node
  "A claim produced by comparing two independent claim nodes."
  [claim rule left right]
  (node claim {:basis/kind :compared
               :basis/rule rule
               :basis/left left
               :basis/right right}))

(defn unknown-node
  "A claim whose support is missing; reason is an open keyword."
  [claim reason]
  (node claim {:basis/kind :unknown
               :basis/reason reason}))

(defn exception-node
  "A claim with an explicit finding/exception."
  [claim finding]
  (node claim {:basis/kind :exception
               :basis/finding finding}))

;; ==========
;; Read-only operations

(defn basis-kind
  "Return the basis kind of a claim node."
  [node]
  (get-in node [:claim-node/basis :basis/kind]))
