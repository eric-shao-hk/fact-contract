(ns fact-contract.eql
  "Minimal EQL executor for Fulcro component-tree queries.

  Reads are resolved from a dashboard graph built over the fixture databook
  and the configured evidence store. Unknown attributes are omitted so Fulcro
  can mark them missing. Mutation dispatch will be added in a follow-up; for
  now read queries are served only."
  (:require
   [fact-contract.databook-view :as view]))

(defn dashboard-data
  [{:keys [databook store]}]
  {:ui/databook (view/enriched-databook databook store)
   :ui/store-info (view/store-info-response databook store)
   :ui/store-history (view/databook-history-response databook store)})

(defn- root-value
  [ctx key]
  (cond
    (= :ui/dashboard key) (dashboard-data ctx)
    (= :ui/databook key) (view/enriched-databook (:databook ctx) (:store ctx))
    (= :ui/store-info key) (view/store-info-response (:databook ctx)
                                                     (:store ctx))
    (= :ui/store-history key) (view/databook-history-response (:databook ctx)
                                                              (:store ctx))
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

(defn execute
  "Execute an EQL request. Returns {:status n :body data}."
  [ctx query]
  {:status 200
   :body (execute-query ctx query)})
