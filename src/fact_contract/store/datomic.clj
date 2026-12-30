(ns fact-contract.store.datomic
  "Minimal Datomic Local evidence store for databook revisions and finding
  reviews.

  Databook payloads and review payloads are stored as EDN strings while key
  lookup fields are indexed as scalar attributes. Datomic history/as-of gives
  evidence-version replay without trying to reconstruct QBO history."
  (:require
   [clojure.edn :as edn]
   [datomic.client.api :as d]
   [datomic.local :as datomic-local]
   [fact-contract.adapters.evidence :as evidence])
  (:import
   (java.io ByteArrayInputStream ByteArrayOutputStream)
   (java.time Instant)
   (java.util Base64 UUID)
   (java.util.zip GZIPInputStream GZIPOutputStream)))

(def schema
  [{:db/ident :databook/id
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :databook/revision-id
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
   {:db/ident :databook/chunk
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/many}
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
     :db-name db-name
     :system (:system config)
     :storage-dir (:storage-dir config)}))

(defn close!
  "Release the local database handle without deleting durable data."
  [{:keys [db-name system storage-dir]}]
  (when (and db-name system)
    (try
      (datomic-local/release-db
       (cond-> {:system system :db-name db-name}
         storage-dir (assoc :storage-dir storage-dir)))
      (catch Exception _ nil)))
  nil)

(defn- gzip-base64
  [s]
  (let [out (ByteArrayOutputStream.)]
    (with-open [gzip (GZIPOutputStream. out)]
      (.write gzip (.getBytes s "UTF-8")))
    (.encodeToString (Base64/getEncoder) (.toByteArray out))))

(defn- ungzip-base64
  [s]
  (let [bytes (.decode (Base64/getDecoder) s)]
    (with-open [gzip (GZIPInputStream. (ByteArrayInputStream. bytes))]
      (slurp gzip))))

(defn- parse-payload
  [payload]
  (when payload (edn/read-string payload)))

(defn- encode-payload-chunks
  [databook]
  (let [encoded (gzip-base64 (pr-str databook))
        chunk-size 3000]
    (mapv (fn [i]
            (str (format "%06d:" i)
                 (subs encoded (* i chunk-size)
                       (min (count encoded) (* (inc i) chunk-size)))))
          (range (int (Math/ceil (/ (count encoded) chunk-size)))))))

(defn- decode-payload-chunks
  [chunks]
  (when (seq chunks)
    (->> chunks
         sort
         (map #(subs % 7))
         (apply str)
         ungzip-base64
         parse-payload)))

(defn- revision-rows
  [db id]
  (->> (d/q '[:find ?rid ?stored ?hash ?title ?mode ?synthetic ?chunk
              :in $ ?id
              :where
              [?e :databook/id ?id]
              [?e :databook/revision-id ?rid]
              [?e :databook/stored-at ?stored]
              [?e :databook/content-hash ?hash]
              [?e :databook/title ?title]
              [?e :databook/mode ?mode]
              [?e :databook/synthetic ?synthetic]
              [?e :databook/chunk ?chunk]]
            db id)
       (reduce (fn [acc [rid stored hash title mode synthetic chunk]]
                 (let [entry (get acc rid
                                  {:revision-id rid
                                   :stored-at stored
                                   :content-hash hash
                                   :databook/title title
                                   :databook/mode mode
                                   :databook/synthetic synthetic
                                   :chunks []})]
                   (assoc acc rid (update entry :chunks conj chunk))))
               {})))

(defn- decode-revision
  [{:keys [chunks] :as row}]
  (-> (dissoc row :chunks)
      (assoc :databook (decode-payload-chunks chunks))))

(defn- revisions-in-db
  [db id]
  (->> (revision-rows db id)
       vals
       (map decode-revision)
       (sort-by :stored-at)
       vec))

(defn- latest-revision
  [db id]
  (last (revisions-in-db db id)))

(defn put-databook!
  "Append a databook revision under id and return revision metadata plus
  transaction time. The payload is compressed and chunked so it fits Datomic
  Local value limits. Revisions are immutable, so Datomic history is
  append-only. Storing the same content again is a no-op."
  [conn id databook]
  (let [hash (evidence/content-hash databook)
        current (latest-revision (d/db conn) id)]
    (if (= hash (:content-hash current))
      {:databook/id id
       :revision-id (:revision-id current)
       :content-hash hash
       :tx-time (:t (d/db conn))
       :unchanged? true}
      (let [revision-id (str id "-" (UUID/randomUUID))
            tx (d/transact
                conn
                {:tx-data
                 [{:databook/revision-id revision-id
                   :databook/id id
                   :databook/title (:databook/title databook)
                   :databook/mode (:databook/mode databook)
                   :databook/synthetic (boolean (:databook/synthetic databook))
                   :databook/stored-at (str (Instant/now))
                   :databook/content-hash hash
                   :databook/chunk (encode-payload-chunks databook)}]})]
        {:databook/id id
         :revision-id revision-id
         :content-hash hash
         :tx-time (:t (:db-after tx))}))))

(defn get-databook
  [conn id]
  (:databook (latest-revision (d/db conn) id)))

(defn databook-as-of
  [conn id t]
  (:databook (latest-revision (d/as-of (d/db conn) t) id)))

(defn databook-history
  [conn id]
  (revisions-in-db (d/db conn) id))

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
