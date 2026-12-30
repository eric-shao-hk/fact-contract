(ns fact-contract.store.datomic
  "Minimal Datomic Local evidence store for databook revisions and finding
  reviews.

  Databook payloads and review payloads are stored as EDN strings while key
  lookup fields are indexed as scalar attributes. Datomic history/as-of gives
  evidence-version replay without trying to reconstruct QBO history."
  (:require
   [clojure.edn :as edn]
   [datomic.client.api :as d]
   [fact-contract.adapters.evidence :as evidence])
  (:import (java.time Instant)))

(def schema
  [{:db/ident :databook/id
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :databook/title
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/mode
    :db/valueType :db.type/keyword
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/synthetic
    :db/valueType :db.type/boolean
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/stored-at
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/content-hash
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/payload
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :finding-review/id
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :finding-review/finding-id
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :finding-review/reviewer
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :finding-review/conclusion
    :db/valueType :db.type/keyword
    :db/cardinality :db.cardinality/one}
   {:db/ident :finding-review/reviewed-at
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :finding-review/payload
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}])

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- schema-installed?
  [db]
  (seq (d/q '[:find ?e :where [?e :db/ident :databook/id]] db)))

(defn ensure-database!
  [client db-name]
  (when-not (some #{db-name} (d/list-databases client {}))
    (d/create-database client {:db-name db-name}))
  db-name)

(defn open
  "Open a Datomic Local connection and install the minimal evidence schema."
  [{:keys [db-name] :or {db-name "fact-contract"} :as config}]
  (let [client-config (dissoc config :db-name)
        client (d/client client-config)
        _ (ensure-database! client db-name)
        conn (d/connect client {:db-name db-name})]
    (when-not (schema-installed? (d/db conn))
      (d/transact conn {:tx-data schema}))
    {:client client
     :conn conn
     :db-name db-name}))

(defn close!
  [{:keys [client db-name system storage-dir]}]
  (when (and client db-name)
    (try
      (let [ns (find-ns 'datomic.local)]
        (if ns
          ((ns-resolve ns 'release-db)
           (cond-> {:system system :db-name db-name}
             storage-dir (assoc :storage-dir storage-dir)))
          (d/delete-database client {:db-name db-name})))
      (catch Exception _ nil)))
  nil)

(defn- parse-payload
  [payload]
  (when payload (edn/read-string payload)))

(defn put-databook!
  "Store/update a databook revision under id and return content hash plus
  transaction time. The payload is serialized as EDN; Datomic history keeps
  previous payload values."
  [conn id databook]
  (let [hash (evidence/content-hash databook)
        tx (d/transact
            conn
            {:tx-data
             [{:databook/id id
               :databook/title (:databook/title databook)
               :databook/mode (:databook/mode databook)
               :databook/synthetic (boolean (:databook/synthetic databook))
               :databook/stored-at (str (Instant/now))
               :databook/content-hash hash
               :databook/payload (pr-str databook)}]})]
    {:databook/id id
     :content-hash hash
     :tx-time (:t (:db-after tx))}))

(defn- databook-in-db
  [db id]
  (let [rows (d/q '[:find ?p :in $ ?id
                    :where
                    [?e :databook/id ?id]
                    [?e :databook/payload ?p]]
                  db id)]
    (parse-payload (ffirst rows))))

(defn get-databook
  [conn id]
  (databook-in-db (d/db conn) id))

(defn databook-as-of
  [conn id t]
  (databook-in-db (d/as-of (d/db conn) t) id))

(defn databook-history
  [conn id]
  (->> (d/q '[:find ?payload ?tx ?added :in $ ?id
              :where
              [?e :databook/id ?id]
              [?e :databook/payload ?payload ?tx ?added]]
            (d/history (d/db conn)) id)
       (filter (fn [[_ _ added]] (true? added)))
       (map (fn [[payload tx _]]
              {:tx-time tx :databook (parse-payload payload)}))
       (sort-by :tx-time)
       vec))

(defn put-finding-review!
  [conn review]
  (let [tx (d/transact
            conn
            {:tx-data
             [{:finding-review/id (:finding-review/id review)
               :finding-review/finding-id (:finding-review/finding-id review)
               :finding-review/reviewer (:finding-review/reviewer review)
               :finding-review/conclusion (:finding-review/conclusion review)
               :finding-review/reviewed-at (:finding-review/reviewed-at review)
               :finding-review/payload (pr-str review)}]})]
    {:review review
     :tx-time (:t (:db-after tx))}))

(defn- reviews-in-db
  [db]
  (->> (d/q '[:find ?payload :where
              [?e :finding-review/id]
              [?e :finding-review/payload ?payload]]
            db)
       (map (comp parse-payload first))
       (sort-by :finding-review/id)
       vec))

(defn finding-reviews
  [conn]
  (reviews-in-db (d/db conn)))

(defn finding-reviews-as-of
  [conn t]
  (reviews-in-db (d/as-of (d/db conn) t)))
