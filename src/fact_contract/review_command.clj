(ns fact-contract.review-command
  "Finding-review write command shared by REST and EQL transports."
  (:require
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.databook-view :as view]
   [fact-contract.store.finding-review :as review-store])
  (:import
   (java.time Instant)
   (java.util UUID)))

(defn conclusion-keyword
  [value]
  (cond
    (keyword? value) value
    (string? value) (keyword value)
    :else value))

(defn normalize-response-evidence-refs
  [refs]
  (mapv (fn [ref]
          (-> ref
              (update :evidence/source keyword)
              (update :evidence/source-tier keyword)
              (update :evidence/record-type keyword)))
        (or refs [])))

(defn create-finding-review!
  "Validate and persist a finding review from transport-level input.
  Returns {:status n :review ... :entry ... :flat-entry ...} on creation or
  {:status n :body {:error ...}} on failure."
  [{:keys [databook store]} input]
  (let [finding-id (:finding-id input)
        finding (view/finding-by-id databook finding-id)]
    (if-not finding
      {:status 404 :body {:error "finding not found"}}
      (try
        (let [reviewed-at (or (:reviewed-at input) (str (Instant/now)))
              review (finding-review/finding-review
                      {:id (or (:review-id input)
                               (str "finding-review-" (UUID/randomUUID)))
                       :finding-id finding-id
                       :reviewer (:reviewer input)
                       :management-response (:management-response input)
                       :response-evidence-refs
                       (normalize-response-evidence-refs
                        (:response-evidence-refs input))
                       :conclusion (conclusion-keyword (:conclusion input))
                       :reviewed-evidence-hashes (finding-review/evidence-hashes
                                                  finding)
                       :reviewed-at reviewed-at})]
          (review-store/put-review! store review)
          {:status 201
           :review review
           :entry (view/review-entry databook review)
           :flat-entry (view/flat-review-entry databook review)})
        (catch Exception _
          {:status 400 :body {:error "invalid finding review"}})))))
