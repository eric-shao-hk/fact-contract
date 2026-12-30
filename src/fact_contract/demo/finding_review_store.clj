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
  "Store the latest review for a finding id."
  [store review]
  (swap! store assoc (:finding-review/finding-id review) review)
  review)

(defn get-review
  [store finding-id]
  (get @store finding-id))

(defn review-map
  [store]
  @store)

(defn all-reviews
  [store]
  (->> (vals @store)
       (sort-by :finding-review/id)
       vec))
