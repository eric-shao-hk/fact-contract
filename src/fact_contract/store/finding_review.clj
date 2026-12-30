(ns fact-contract.store.finding-review
  "Finding-review store protocol with in-memory and Datomic implementations."
  (:require [fact-contract.store.datomic :as datomic-store]))

(defprotocol FindingReviewStore
  (put-review! [store review])
  (reviews-for [store finding-id])
  (get-review [store finding-id])
  (review-map [store])
  (all-reviews [store])
  (backend [store])
  (datomic-conn [store])
  (databook-history [store databook-id])
  (close! [store]))

(defrecord MemoryStore [state]
  FindingReviewStore
  (put-review! [_ review]
    (swap! state update (:finding-review/finding-id review)
           (fnil conj []) review)
    review)

  (reviews-for [_ finding-id]
    (get @state finding-id []))

  (get-review [this finding-id]
    (last (reviews-for this finding-id)))

  (review-map [_]
    (into {} (map (fn [[finding-id reviews]]
                    [finding-id (last reviews)]))
          @state))

  (all-reviews [_]
    (->> (vals @state)
         (mapcat identity)
         (sort-by :finding-review/id)
         vec))

  (backend [_] :memory)

  (datomic-conn [_] nil)

  (databook-history [_ _] [])

  (close! [_] nil))

(defrecord DatomicStore [datomic conn]
  FindingReviewStore
  (put-review! [_ review]
    (datomic-store/put-finding-review! conn review)
    review)

  (reviews-for [_ finding-id]
    (->> (datomic-store/finding-reviews conn)
         (filter #(= finding-id (:finding-review/finding-id %)))
         (sort-by (juxt :finding-review/reviewed-at :finding-review/id))
         vec))

  (get-review [this finding-id]
    (last (reviews-for this finding-id)))

  (review-map [this]
    (let [reviews (all-reviews this)]
      (into {} (map (fn [review]
                      [(:finding-review/finding-id review) review]))
            reviews)))

  (all-reviews [_]
    (sort-by (juxt :finding-review/reviewed-at :finding-review/id)
             (datomic-store/finding-reviews conn)))

  (backend [_] :datomic)

  (datomic-conn [_] conn)

  (databook-history [_ databook-id]
    (datomic-store/databook-history conn databook-id))

  (close! [_]
    (datomic-store/close! datomic)))

(defn memory-store
  []
  (->MemoryStore (atom {})))

(defn open-datomic-store
  [datomic-config]
  (let [datomic (datomic-store/open datomic-config)]
    (->DatomicStore datomic (:conn datomic))))
