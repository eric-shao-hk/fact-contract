(ns fact-contract.statement-figure-review
  "Review status for a statement figure's evidence version.

  `review-status` replaces the vague internal word \"gate\": it states whether
  a review is unreviewed, current for the evidence, stale, scoped to another
  figure, or malformed."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.domain :as domain]))

(s/def ::review-status
  #{:unreviewed
    :current
    :stale
    :invalid-review
    :scope-mismatch})

(defn review-status
  "Return the review status for a statement-figure key, review and current
  evidence version.

  - :unreviewed     no review record
  - :invalid-review review metadata fails shape validation
  - :scope-mismatch review is for a different statement-figure key
  - :stale          review is for a different evidence version
  - :current        review matches scope and evidence version"
  [statement-figure-key review current-evidence-version]
  (cond
    (nil? review)
    :unreviewed

    (not (s/valid? ::domain/statement-figure-review review))
    :invalid-review

    (not= statement-figure-key (:statement-figure-key review))
    :scope-mismatch

    (not= current-evidence-version (:reviewed-evidence-version review))
    :stale

    :else
    :current))
