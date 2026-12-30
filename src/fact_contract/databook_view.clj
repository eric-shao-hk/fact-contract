(ns fact-contract.databook-view
  "Shared read-model helpers for REST and EQL adapters.

  These functions combine the fixture databook with effective finding reviews
  and persisted store metadata. They are pure read transforms over the store
  protocol so both transports expose the same shapes."
  (:require
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.store.finding-review :as review-store]))

(defn finding-by-id
  [databook finding-id]
  (first (filter #(= finding-id (:finding/id %))
                 (:databook/findings databook))))

(defn review-entry
  "REST-shaped review entry with nested review map plus derived status."
  [databook review]
  (let [finding (finding-by-id databook (:finding-review/finding-id review))
        status (if finding
                 (finding-review/review-status review finding)
                 :target-mismatch)]
    (cond-> {:finding-review review
             :finding-review/status status}
      finding (assoc :finding-review/finding-status
                     (finding-review/effective-status finding review)))))

(defn flat-review-entry
  "Flattened normalized review entity for EQL/Fulcro graphs."
  [databook review]
  (let [{:keys [finding-review] :as entry} (review-entry databook review)]
    (merge finding-review
           (select-keys entry [:finding-review/status
                               :finding-review/finding-status]))))

(defn all-review-entries
  [databook store]
  (mapv #(review-entry databook %) (review-store/all-reviews store)))

(defn all-flat-review-entries
  [databook store]
  (mapv #(flat-review-entry databook %) (review-store/all-reviews store)))

(defn apply-finding-reviews
  [databook store]
  (let [reviews (review-store/review-map store)]
    (assoc databook
           :databook/findings
           (mapv (fn [finding]
                   (if-let [review (get reviews (:finding/id finding))]
                     (assoc finding :finding/status
                            (finding-review/effective-status finding review))
                     finding))
                 (:databook/findings databook)))))

(defn enriched-databook
  "Databook with effective finding statuses and review history attached to
  each finding, ready for graph queries or the UI."
  [databook store]
  (let [reviews (all-flat-review-entries databook store)
        reviews-by-finding (group-by :finding-review/finding-id reviews)
        databook (apply-finding-reviews databook store)]
    (assoc databook
           :databook/finding-reviews reviews
           :databook/findings
           (mapv (fn [finding]
                   (assoc finding :finding/reviews
                          (vec (reverse
                                (sort-by :finding-review/reviewed-at
                                         (get reviews-by-finding
                                              (:finding/id finding) []))))))
                 (:databook/findings databook)))))

(defn revision-summary
  [revision]
  (let [databook (:databook revision)]
    {:databook/revision-id (:revision-id revision)
     :databook/stored-at (:stored-at revision)
     :databook/content-hash (:content-hash revision)
     :databook/id (:databook/id databook)
     :databook/title (:databook/title databook)
     :databook/mode (:databook/mode databook)
     :databook/synthetic (:databook/synthetic databook)
     :databook/counts (:databook/counts databook)}))

(defn databook-history-response
  [databook store]
  (let [id (:databook/id databook)
        revisions (mapv revision-summary
                        (review-store/databook-history store id))]
    {:store/backend (name (review-store/backend store))
     :databook/id id
     :databook/revision-count (count revisions)
     :databook/revisions revisions}))

(defn store-info-response
  [databook store]
  {:store/backend (name (review-store/backend store))
   :databook/id (:databook/id databook)
   :databook/revision-count
   (count (review-store/databook-history store (:databook/id databook)))})
