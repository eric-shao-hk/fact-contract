(ns fact-contract.system
  "Integrant system for the first fixture-backed demo runtime.

  Integrant owns application lifecycle only: config, fixture data book, HTTP
  handler, and HTTP server. Domain, accounting, adapter, and forensic
  namespaces remain pure functions and data."
  (:require
   [fact-contract.demo.fixture-databook :as fixture-databook]
   [fact-contract.store.datomic :as datomic-store]
   [fact-contract.store.finding-review :as review-store]
   [fact-contract.web :as web]
   [integrant.core :as ig]))

(defmethod ig/init-key :fact-contract/config
  [_ config]
  config)

(defmethod ig/init-key :fact-contract/databook
  [_ _]
  (fixture-databook/fixture-databook))

(defmethod ig/init-key :fact-contract/finding-review-store
  [_ {:keys [config databook]}]
  (case (:store-backend config)
    :datomic
    (let [store (review-store/open-datomic-store (:datomic config))]
      (datomic-store/put-databook! (review-store/datomic-conn store)
                                   (:databook/id databook)
                                   databook)
      store)
    (review-store/memory-store)))

(defmethod ig/halt-key! :fact-contract/finding-review-store
  [_ store]
  (review-store/close! store))

(defmethod ig/init-key :fact-contract/web/handler
  [_ {:keys [databook store]}]
  (web/make-handler databook store))

(defmethod ig/init-key :fact-contract/web/server
  [_ {:keys [handler config]}]
  (web/start-server handler (:port config)))

(defmethod ig/halt-key! :fact-contract/web/server
  [_ server-info]
  (web/stop-server server-info))

(defn system-config
  "Build the Integrant config map for the fixture demo."
  ([] (system-config {}))
  ([{:keys [port store-backend datomic]
     :or {port 8080 store-backend :memory}}]
   {:fact-contract/config {:port port
                           :store-backend store-backend
                           :datomic datomic}
    :fact-contract/databook {}
    :fact-contract/finding-review-store
    {:config (ig/ref :fact-contract/config)
     :databook (ig/ref :fact-contract/databook)}
    :fact-contract/web/handler {:databook (ig/ref :fact-contract/databook)
                                :store (ig/ref :fact-contract/finding-review-store)}
    :fact-contract/web/server {:handler (ig/ref :fact-contract/web/handler)
                               :config (ig/ref :fact-contract/config)}}))

(defn start!
  ([] (start! {}))
  ([opts]
   (ig/init (system-config opts))))

(defn stop!
  [system]
  (ig/halt! system)
  nil)

(defn datomic-demo-config
  "Durable Datomic Local config for the optional demo Datomic profile."
  []
  (let [storage-dir (or (System/getenv "FACT_CONTRACT_DATOMIC_DIR")
                        (str (System/getProperty "user.home")
                             "/.local/share/fact-contract/datomic"))]
    {:server-type :datomic-local
     :system "fact-contract"
     :storage-dir storage-dir
     :db-name "fact-contract-demo"}))

(defn demo-options
  "Parse demo CLI args: optional port and optional store backend
  (`memory` default or `datomic`)."
  [args]
  (let [port (if-let [arg (first args)]
               (Integer/parseInt arg)
               8080)
        backend (if (= "datomic" (second args))
                  :datomic
                  :memory)]
    (cond-> {:port port
             :store-backend backend}
      (= :datomic backend) (assoc :datomic (datomic-demo-config)))))

(defn -main
  [& args]
  (let [opts (demo-options args)
        system (start! opts)
        actual-port (get-in system [:fact-contract/web/server :port])
        url (str "http://localhost:" actual-port)]
    (println (str "Fulcro UI (primary): " url "/fulcro"))
    (println (str "Classic fallback: " url "/classic"))
    (println (str "Store backend: " (name (:store-backend opts))))
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. (reify Runnable
                                 (run [_] (stop! system)))))
    @(promise)))
