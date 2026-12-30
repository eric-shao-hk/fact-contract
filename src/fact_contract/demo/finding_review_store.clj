(ns fact-contract.demo.finding-review-store
  "In-memory finding-review store for the first demo runtime.

  State is held in an atom owned by the Integrant system. Persistence and
  multi-user concurrency are not implemented yet; this demonstrates the
  finding-review workflow only."
  (:require [fact-contract.core.finding-review :as finding-review]))

(defn create-store
  []
  (atom {}))

(defn put-review!
  "Append a review to the finding's in-memory review history."
  [store review]
  (swap! store update (:finding-review/finding-id review)
         (fnil conj []) review)
  review)

(defn reviews-for
  [store finding-id]
  (get @store finding-id []))

(defn get-review
  "Return the latest review for a finding id, if any."
  [store finding-id]
  (last (reviews-for store finding-id)))

(defn review-map
  "Return a map of finding-id -> latest review."
  [store]
  (into {} (map (fn [[finding-id reviews]]
                  [finding-id (last reviews)]))
        @store))

(defn all-reviews
  "Return all review history across findings."
  [store]
  (->> (vals @store)
       (mapcat identity)
       (sort-by :finding-review/id)
       vec))
