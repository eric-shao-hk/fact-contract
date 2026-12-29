(ns fact-contract.claim
  "Vendor-neutral claim-centered domain model.

  A Claim is metadata plus an optional value. A Basis explains why a Claim is
  asserted: direct evidence, composition, comparison, a missing-evidence gap,
  or an explicit exception. A DrillNode pairs a Claim with its Basis and,
  recursively, its child DrillNodes.

  There is no QuickBooks or Plaid vocabulary in this namespace."
  (:require [clojure.spec.alpha :as s]))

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

(s/def :claim/scope
  (s/and map?
         seq
         #(every? keyword? (keys %))
         #(every? some? (vals %))))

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
                       :evidence/record-id]
                 :opt [:evidence/locator
                       :evidence/captured-at
                       :evidence/content-hash])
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

(s/def :finding/type keyword?)
(s/def :finding/message (s/and string? not-empty))
(s/def :finding/evidence-refs (s/coll-of ::evidence-ref :kind vector?))

(s/def ::finding
  (s/and (s/keys :req [:finding/type :finding/message]
                 :opt [:finding/evidence-refs])
         (fn [m] (every? #{:finding/type :finding/message :finding/evidence-refs} (keys m)))))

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
;; Drill node

(defn- supported-basis?
  [basis]
  (contains? #{:evidenced :composed :compared} (:basis/kind basis)))

(defn- node-value-consistent?
  [node]
  (or (not (supported-basis? (get-in node [:drill/basis])))
      (some? (get-in node [:drill/claim :claim/value]))))

(s/def ::drill-node
  (s/and (exact-keys? #{:drill/claim :drill/basis})
         (fn [node]
           (let [claim (:drill/claim node)
                 basis (:drill/basis node)]
             (and (s/valid? ::claim claim)
                  (s/valid? ::basis basis)
                  (node-value-consistent? node)
                  (case (:basis/kind basis)
                    :composed (every? #(s/valid? ::drill-node %)
                                      (:basis/children basis))
                    :compared (and (s/valid? ::drill-node (:basis/left basis))
                                   (s/valid? ::drill-node (:basis/right basis)))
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

  The tier describes provenance, not a universal sufficiency guarantee: a
  ledger row is internal bookkeeping evidence, not proof that an economic event
  occurred."
  [{:keys [source source-tier record-type record-id locator captured-at content-hash]}]
  (let [ref (cond-> {:evidence/source source
                     :evidence/source-tier source-tier
                     :evidence/record-type record-type
                     :evidence/record-id record-id}
              (some? locator) (assoc :evidence/locator locator)
              (some? captured-at) (assoc :evidence/captured-at captured-at)
              (some? content-hash) (assoc :evidence/content-hash content-hash))]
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
  "Build a finding used inside an exception basis."
  [{:keys [type message evidence-refs]}]
  (ensure-valid!
   ::finding
   (cond-> {:finding/type type :finding/message message}
     (some? evidence-refs) (assoc :finding/evidence-refs (vec evidence-refs)))
   "finding"))

(defn- node
  [claim basis]
  (ensure-valid! ::drill-node
                 {:drill/claim claim
                  :drill/basis basis}
                 "drill node"))

(defn evidenced-node
  "A claim directly supported by one or more cited evidence references within
  its own scope. This is not real-world verification or proof of sufficiency
  for every assertion; the claim's :claim/assertion and evidence tier say what
  kind of support is being asserted."
  [claim evidence-refs]
  (node claim {:basis/kind :evidenced
               :basis/evidence-refs (vec evidence-refs)}))

(defn composed-node
  "A claim composed from child drill nodes by a composition rule."
  [claim rule children]
  (node claim {:basis/kind :composed
               :basis/rule rule
               :basis/children (vec children)}))

(defn compared-node
  "A claim produced by comparing two independent drill nodes."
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
  [node]
  (get-in node [:drill/basis :basis/kind]))

(defn drill-status
  "Return :supported, :unknown, or :exception, propagating child status
  through composed and compared nodes.

  :supported only means the local basis is supported at the claim's scope;
  it does not mean an auditor or DD advisor has verified the claim as true."
  [{:keys [drill/basis]}]
  (letfn [(status [basis]
            (case (:basis/kind basis)
              :evidenced :supported
              :unknown :unknown
              :exception :exception
              :composed (let [statuses (map (comp status :drill/basis) (:basis/children basis))]
                          (cond
                            (some #{:exception} statuses) :exception
                            (some #{:unknown} statuses) :unknown
                            :else :supported))
              :compared (let [statuses (map (comp status :drill/basis)
                                            [(:basis/left basis)
                                             (:basis/right basis)])]
                          (cond
                            (some #{:exception} statuses) :exception
                            (some #{:unknown} statuses) :unknown
                            :else :supported))))]
    (status basis)))

(defn supported?
  [node]
  (= :supported (drill-status node)))

(defn evidence-refs
  "Collect all terminal evidence references in a drill node."
  [{:keys [drill/basis]}]
  (letfn [(collect [b]
            (case (:basis/kind b)
              :evidenced (:basis/evidence-refs b)
              :composed (vec (mapcat (comp collect :drill/basis) (:basis/children b)))
              :compared (vec (mapcat (comp collect :drill/basis)
                                     [(:basis/left b)
                                      (:basis/right b)]))
              :unknown []
              :exception (vec (get-in b [:basis/finding :finding/evidence-refs] []))))]
    (collect basis)))
