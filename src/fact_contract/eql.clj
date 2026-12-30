(ns fact-contract.eql
  "Minimal EQL executor for Fulcro component-tree queries.

  Reads are resolved from a dashboard graph built over the fixture databook
  and the configured evidence store. Unknown attributes are omitted so Fulcro
  can mark them missing. Mutations dispatch to shared commands that write
  through the configured store (memory or Datomic)."
  (:require
   [fact-contract.databook-view :as view]
   [fact-contract.review-command :as review-command])
  (:import
   (java.math BigDecimal)))

(defn dashboard-data
  [{:keys [databook store]}]
  {:dashboard/databook (view/enriched-databook databook store)
   :dashboard/store-info (view/store-info-response databook store)
   :dashboard/store-history (view/databook-history-response databook store)})

(defn- root-value
  [ctx key]
  (cond
    (= :dashboard key) (dashboard-data ctx)
    (= :dashboard/databook key)
    (view/enriched-databook (:databook ctx) (:store ctx))
    (= :dashboard/store-info key)
    (view/store-info-response (:databook ctx) (:store ctx))
    (= :dashboard/store-history key)
    (view/databook-history-response (:databook ctx) (:store ctx))
    :else nil))

(declare resolve-value)

(defn- resolve-item
  [ctx data item acc]
  (cond
    (= '* item)
    (merge acc data)

    (keyword? item)
    (if (contains? data item)
      (assoc acc item (get data item))
      acc)

    (map? item)
    (reduce-kv
     (fn [a join-key subquery]
       (if (contains? data join-key)
         (assoc a join-key
                (resolve-value ctx (get data join-key) subquery))
         a))
     acc
     item)

    (seq? item)
    (let [k (first item)]
      (if (keyword? k)
        (if (contains? data k)
          (assoc acc k (get data k))
          acc)
        acc))

    :else acc))

(defn- resolve-entity
  [ctx data query]
  (reduce (fn [acc item] (resolve-item ctx data item acc))
          {}
          query))

(defn- resolve-value
  [ctx value subquery]
  (cond
    (nil? value) nil
    (vector? value) (mapv #(resolve-entity ctx % subquery) value)
    (map? value) (resolve-entity ctx value subquery)
    :else value))

(defn- resolve-root-item
  [ctx item acc]
  (cond
    (keyword? item)
    (if-let [value (root-value ctx item)]
      (assoc acc item value)
      acc)

    (map? item)
    (reduce-kv
     (fn [a join-key subquery]
       (if-let [value (root-value ctx join-key)]
         (assoc a join-key (resolve-value ctx value subquery))
         a))
     acc
     item)

    (seq? item)
    (let [k (first item)]
      (if (keyword? k)
        (if-let [value (root-value ctx k)]
          (assoc acc k value)
          acc)
        acc))

    :else acc))

(defn execute-query
  "Execute a read EQL query against the dashboard context."
  [ctx query]
  (reduce (fn [acc item] (resolve-root-item ctx item acc))
          {}
          query))

(defn- mutation-request?
  [query]
  (and (vector? query)
       (= 1 (count query))
       (seq? (first query))
       (symbol? (first (first query)))))

(defn- execute-mutation
  [ctx query]
  (let [expr (first query)
        sym (first expr)
        params (second expr)]
    (case (name sym)
      "save-finding-review"
      (let [{:keys [status body]}
            (review-command/create-finding-review! ctx params)]
        {:status (if (= 201 status) 200 status)
         :body (if (= 201 status) {} body)})
      {:status 400
       :body {:error (str "unknown mutation: " (name sym))}})))

(defn- transit-value
  "Convert values with no ClojureScript counterpart (BigDecimal) into
  display-safe strings before Transit encoding."
  [value]
  (cond
    (instance? BigDecimal value) (str value)
    (map? value) (persistent!
                  (reduce-kv (fn [m k v]
                               (assoc! m k (transit-value v)))
                             (transient {})
                             value))
    (vector? value) (mapv transit-value value)
    (set? value) (into #{} (map transit-value) value)
    (sequential? value) (mapv transit-value value)
    :else value))

(defn execute
  "Execute an EQL read or mutation request. Returns {:status n :body data}."
  [ctx query]
  (if (mutation-request? query)
    (execute-mutation ctx query)
    {:status 200
     :body (transit-value (execute-query ctx query))}))
