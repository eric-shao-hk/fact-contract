(ns fact-contract.core.review
  "Advisor review conclusions bound to claim and evidence versions.

  A Review records who reviewed a claim, which claim version they saw, which
  evidence hashes they saw, and their conclusion. review-status recomputes
  whether that review is still current or has become stale."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.drill :as drill]))

;; ==========
;; Specs

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

(s/def :review/id (s/and string? not-empty))
(s/def :review/target-claim-id (s/and string? not-empty))
(s/def :review/target-claim-version (s/and string? not-empty))
(s/def :review/reviewer (s/and string? not-empty))
(s/def :review/conclusion #{:no-exception :exception :open-item})
(s/def :review/reviewed-evidence-hashes
  (s/coll-of (s/and string? not-empty) :kind set?))
(s/def :review/reviewed-at (s/and string? not-empty))

(s/def ::review
  (s/and (s/keys :req [:review/id
                       :review/target-claim-id
                       :review/target-claim-version
                       :review/reviewer
                       :review/conclusion
                       :review/reviewed-evidence-hashes
                       :review/reviewed-at])
         (exact-keys? #{:review/id
                        :review/target-claim-id
                        :review/target-claim-version
                        :review/reviewer
                        :review/conclusion
                        :review/reviewed-evidence-hashes
                        :review/reviewed-at})))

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

(defn- ensure-valid-node!
  [node]
  (ensure-valid! ::claim/claim-node node "claim node"))

;; ==========
;; Constructor

(defn review
  "Build a review bound to a target claim version and evidence hash set.
  reviewed-evidence-hashes should normally come from drill/evidence-hashes."
  [{:keys [id target-claim-id target-claim-version reviewer conclusion
           reviewed-evidence-hashes reviewed-at]}]
  (when (nil? reviewed-evidence-hashes)
    (invalid! "Invalid review"
              {:spec ::review
               :value {:review/id id
                       :review/target-claim-id target-claim-id
                       :review/target-claim-version target-claim-version
                       :review/reviewer reviewer
                       :review/conclusion conclusion
                       :review/reviewed-evidence-hashes nil
                       :review/reviewed-at reviewed-at}
               :explain "reviewed-evidence-hashes is required"}))
  (ensure-valid!
   ::review
   {:review/id id
    :review/target-claim-id target-claim-id
    :review/target-claim-version target-claim-version
    :review/reviewer reviewer
    :review/conclusion conclusion
    :review/reviewed-evidence-hashes (set reviewed-evidence-hashes)
    :review/reviewed-at reviewed-at}
   "review"))

;; ==========
;; Read-only operation

(defn review-status
  "Return :current, :stale, or :target-mismatch for a review against the
  current claim node.

  :stale means the target claim id is right but either the claim version or
  the terminal evidence hash set has changed since the review."
  [review node]
  (ensure-valid! ::review review "review")
  (ensure-valid-node! node)
  (let [claim (:claim-node/claim node)
        current-id (:claim/id claim)
        current-version (:claim/version claim)
        current-hashes (drill/evidence-hashes node)]
    (cond
      (not= (:review/target-claim-id review) current-id) :target-mismatch
      (or (not= (:review/target-claim-version review) current-version)
          (not= (:review/reviewed-evidence-hashes review) current-hashes)) :stale
      :else :current)))
