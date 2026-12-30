(ns fact-contract.core.finding-review
  "Review conclusions for standalone forensic findings.

  Claims have their own Review namespace. A standalone finding candidate is not
  a ClaimNode, so its management response and advisor conclusion are bound to
  the finding id and the content hashes of its evidence references. If those
  evidence hashes change, the review becomes :stale."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]))

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

(s/def :finding-review/id (s/and string? not-empty))
(s/def :finding-review/finding-id (s/and string? not-empty))
(s/def :finding-review/reviewer (s/and string? not-empty))
(s/def :finding-review/management-response string?)
(s/def :finding-review/response-evidence-refs
  (s/coll-of ::claim/evidence-ref :kind vector?))
(s/def :finding-review/conclusion #{:no-exception :exception :open-item})
(s/def :finding-review/reviewed-evidence-hashes
  (s/coll-of (s/and string? not-empty) :kind set?))
(s/def :finding-review/reviewed-at (s/and string? not-empty))

(s/def ::finding-review
  (s/and (s/keys :req [:finding-review/id
                       :finding-review/finding-id
                       :finding-review/reviewer
                       :finding-review/management-response
                       :finding-review/response-evidence-refs
                       :finding-review/conclusion
                       :finding-review/reviewed-evidence-hashes
                       :finding-review/reviewed-at])
         (exact-keys? #{:finding-review/id
                        :finding-review/finding-id
                        :finding-review/reviewer
                        :finding-review/management-response
                        :finding-review/response-evidence-refs
                        :finding-review/conclusion
                        :finding-review/reviewed-evidence-hashes
                        :finding-review/reviewed-at})))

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

(defn evidence-hashes
  "Return the set of content hashes carried by a finding's evidence refs."
  [finding]
  (ensure-valid! ::claim/finding finding "finding")
  (set (map :evidence/content-hash (:finding/evidence-refs finding))))

(defn finding-review
  "Build a finding review bound to the finding id and current evidence hashes.
  Management response is optional and defaults to an empty string."
  [{:keys [id finding-id reviewer management-response response-evidence-refs
           conclusion reviewed-evidence-hashes reviewed-at]}]
  (ensure-valid!
   ::finding-review
   {:finding-review/id id
    :finding-review/finding-id finding-id
    :finding-review/reviewer reviewer
    :finding-review/management-response (or management-response "")
    :finding-review/response-evidence-refs (vec (or response-evidence-refs []))
    :finding-review/conclusion conclusion
    :finding-review/reviewed-evidence-hashes (set reviewed-evidence-hashes)
    :finding-review/reviewed-at reviewed-at}
   "finding review"))

(defn review-status
  "Return :current, :stale, or :target-mismatch for a finding review against
  the current finding."
  [review finding]
  (ensure-valid! ::finding-review review "finding review")
  (let [current-hashes (evidence-hashes finding)]
    (cond
      (not= (:finding-review/finding-id review) (:finding/id finding))
      :target-mismatch

      (not= (:finding-review/reviewed-evidence-hashes review) current-hashes)
      :stale

      :else :current)))

(defn effective-status
  "Return the finding status implied by a current review.

  :no-exception -> :dismissed
  :exception    -> :confirmed
  :open-item    -> :answered when a management response is present, else :open

  A nil review, stale review, or target mismatch leaves the finding's original
  status unchanged."
  [finding review]
  (ensure-valid! ::claim/finding finding "finding")
  (if-not review
    (:finding/status finding)
    (if (not= :current (review-status review finding))
      (:finding/status finding)
      (case (:finding-review/conclusion review)
        :no-exception :dismissed
        :exception :confirmed
        :open-item (if (or (seq (:finding-review/management-response review))
                           (seq (:finding-review/response-evidence-refs review)))
                     :answered
                     :open)))))

