(ns fact-contract.core.evidence
  "Evidence sufficiency policy shapes and evaluation.

  A policy maps a claim assertion to a requirement: allowed evidence source
  tiers and a minimum count. Requirements are data, not hard-coded rules in
  the claim core. check-sufficiency reports whether a claim node's terminal
  evidence meets the requirement; it does not turn sufficiency into proof of
  real-world truth."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]))

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

;; ==========
;; Specs

(s/def :requirement/assertion :claim/assertion)
(s/def :requirement/allowed-tiers
  (s/coll-of #{:internal :external :independent} :kind set? :min-count 1))
(s/def :requirement/min-count (s/and int? pos?))

(s/def ::requirement
  (s/and (s/keys :req [:requirement/assertion
                       :requirement/allowed-tiers
                       :requirement/min-count])
         (exact-keys? #{:requirement/assertion
                        :requirement/allowed-tiers
                        :requirement/min-count})))

(s/def :policy/id keyword?)
(s/def :policy/version (s/and string? not-empty))
(s/def :policy/requirements (s/map-of :claim/assertion ::requirement))

(defn- requirements-match-keys?
  [policy]
  (every? (fn [[assertion requirement]]
            (= assertion (:requirement/assertion requirement)))
          (:policy/requirements policy)))

(s/def ::policy
  (s/and (s/keys :req [:policy/id
                       :policy/version
                       :policy/requirements])
         (exact-keys? #{:policy/id
                        :policy/version
                        :policy/requirements})
         requirements-match-keys?))

(s/def :sufficiency/policy-id keyword?)
(s/def :sufficiency/policy-version (s/and string? not-empty))
(s/def :sufficiency/claim-id (s/and string? not-empty))
(s/def :sufficiency/claim-version (s/and string? not-empty))
(s/def :sufficiency/assertion :claim/assertion)
(s/def :sufficiency/evidence-version
  (s/coll-of (s/and string? not-empty) :kind set?))
(s/def :sufficiency/outcome #{:sufficient :insufficient :unknown})
(s/def :sufficiency/reason keyword?)

(def ^:private result-base-keys
  #{:sufficiency/policy-id
    :sufficiency/policy-version
    :sufficiency/claim-id
    :sufficiency/claim-version
    :sufficiency/assertion
    :sufficiency/evidence-version})

(s/def ::sufficient-result
  (s/and (s/keys :req [:sufficiency/policy-id
                       :sufficiency/policy-version
                       :sufficiency/claim-id
                       :sufficiency/claim-version
                       :sufficiency/assertion
                       :sufficiency/evidence-version
                       :sufficiency/outcome])
         (fn [m] (= :sufficient (:sufficiency/outcome m)))
         (exact-keys? (conj result-base-keys :sufficiency/outcome))))

(s/def ::insufficient-result
  (s/and (s/keys :req [:sufficiency/policy-id
                       :sufficiency/policy-version
                       :sufficiency/claim-id
                       :sufficiency/claim-version
                       :sufficiency/assertion
                       :sufficiency/evidence-version
                       :sufficiency/outcome
                       :sufficiency/reason])
         (fn [m] (= :insufficient (:sufficiency/outcome m)))
         (exact-keys? (conj result-base-keys :sufficiency/outcome :sufficiency/reason))))

(s/def ::unknown-result
  (s/and (s/keys :req [:sufficiency/policy-id
                       :sufficiency/policy-version
                       :sufficiency/claim-id
                       :sufficiency/claim-version
                       :sufficiency/assertion
                       :sufficiency/evidence-version
                       :sufficiency/outcome
                       :sufficiency/reason])
         (fn [m] (= :unknown (:sufficiency/outcome m)))
         (exact-keys? (conj result-base-keys :sufficiency/outcome :sufficiency/reason))))

(s/def ::sufficiency-result
  (s/or :sufficient ::sufficient-result
        :insufficient ::insufficient-result
        :unknown ::unknown-result))

;; ==========
;; Boundary validation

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

;; ==========
;; Constructors

(defn requirement
  "Build an evidence requirement for one assertion. :min-count defaults to 1."
  [{:keys [assertion allowed-tiers min-count]}]
  (ensure-valid!
   ::requirement
   {:requirement/assertion assertion
    :requirement/allowed-tiers (set allowed-tiers)
    :requirement/min-count (or min-count 1)}
   "requirement"))

(defn policy
  "Build an evidence sufficiency policy from requirements keyed by assertion."
  [{:keys [id version requirements]}]
  (ensure-valid!
   ::policy
   {:policy/id id
    :policy/version version
    :policy/requirements requirements}
   "policy"))

;; ==========
;; Evaluation

(defn- result-base
  [policy node]
  (let [claim (:claim-node/claim node)]
    {:sufficiency/policy-id (:policy/id policy)
     :sufficiency/policy-version (:policy/version policy)
     :sufficiency/claim-id (:claim/id claim)
     :sufficiency/claim-version (:claim/version claim)
     :sufficiency/assertion (:claim/assertion claim)
     :sufficiency/evidence-version (drill/evidence-hashes node)}))

(defn- sufficient-result
  [base]
  (ensure-valid! ::sufficiency-result
                 (assoc base :sufficiency/outcome :sufficient)
                 "sufficiency result"))

(defn- insufficient-result
  [base reason]
  (ensure-valid! ::sufficiency-result
                 (assoc base
                        :sufficiency/outcome :insufficient
                        :sufficiency/reason reason)
                 "sufficiency result"))

(defn- unknown-result
  [base reason]
  (ensure-valid! ::sufficiency-result
                 (assoc base
                        :sufficiency/outcome :unknown
                        :sufficiency/reason reason)
                 "sufficiency result"))

(defn check-sufficiency
  "Evaluate whether the terminal evidence of a claim node satisfies the policy
  requirement for the claim's assertion. Returns a SufficiencyResult."
  [policy node]
  (ensure-valid! ::policy policy "policy")
  (ensure-valid! ::claim/claim-node node "claim node")
  (let [claim (:claim-node/claim node)
        assertion (:claim/assertion claim)
        requirement (get-in policy [:policy/requirements assertion])
        evidence-refs (drill/evidence-refs node)
        base (result-base policy node)]
    (cond
      (nil? requirement)
      (unknown-result base :no-requirement)

      (empty? evidence-refs)
      (unknown-result base :missing-evidence)

      :else
      (let [allowed-tiers (:requirement/allowed-tiers requirement)
            min-count (:requirement/min-count requirement)
            allowed-count (count (filter #(contains? allowed-tiers
                                                     (:evidence/source-tier %))
                                         evidence-refs))]
        (if (>= allowed-count min-count)
          (sufficient-result base)
          (insufficient-result base :insufficient-evidence))))))

(defn sufficient?
  [result]
  (= :sufficient (:sufficiency/outcome result)))

(defn insufficient?
  [result]
  (= :insufficient (:sufficiency/outcome result)))

(defn unknown?
  [result]
  (= :unknown (:sufficiency/outcome result)))
