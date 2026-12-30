(ns fact-contract.web-eql-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [cognitect.transit :as transit]
   [fact-contract.system :as system])
  (:import
   (java.io ByteArrayInputStream ByteArrayOutputStream)
   (java.net URI)
   (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                    HttpResponse$BodyHandlers)
   (java.nio.charset StandardCharsets)))

(defn- transit-write
  [data]
  (let [out (ByteArrayOutputStream.)]
    (transit/write (transit/writer out :json) data)
    (.toString out "UTF-8")))

(defn- transit-read
  [s]
  (with-open [in (ByteArrayInputStream. (.getBytes s "UTF-8"))]
    (transit/read (transit/reader in :json))))

(defn- post-transit
  [port data]
  (let [client (HttpClient/newHttpClient)
        request (-> (HttpRequest/newBuilder
                     (URI/create (str "http://localhost:" port "/api/eql")))
                    (.header "Content-Type" "application/transit+json")
                    (.header "Accept" "application/transit+json")
                    (.POST (HttpRequest$BodyPublishers/ofString
                            (transit-write data)
                            StandardCharsets/UTF_8))
                    (.build))
        response (.send client request (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode response)
     :body (transit-read (.body response))}))

(def eql-query
  [{:dashboard
    [{:dashboard/databook
      [:databook/id :databook/title :databook/mode
       :databook/counts :databook/figures
       {:databook/findings [:finding/id :finding/status]}]}
     {:dashboard/store-info [:store/backend :databook/revision-count]}]}])

(deftest eql-endpoint-serves-dashboard-query
  (let [system (system/start! {:port 0})
        port (get-in system [:fact-contract/web/server :port])]
    (try
      (let [{:keys [status body]} (post-transit port eql-query)
            dashboard (get-in body [:dashboard])]
        (is (= 200 status))
        (is (= "fixture-databook"
               (get-in dashboard [:dashboard/databook :databook/id])))
        (is (= "Fact Contract Fixture Data Book"
               (get-in dashboard [:dashboard/databook :databook/title])))
        (is (= :fixture (get-in dashboard [:dashboard/databook :databook/mode])))
        (is (= 5 (count (get-in dashboard
                                [:dashboard/databook :databook/findings]))))
        (let [figures (get-in dashboard [:dashboard/databook :databook/figures])
              refused (first (filter #(= :refused (:figure/status %)) figures))]
          (is (= 2 (count figures)))
          (is (= :no-provenance (:figure/reason refused)))
          (is (= ["demo-invoice-1003"] (:figure/missing-entry-ids refused)))
          (is (not (contains? refused :figure/amount))))
        (is (= "memory"
               (get-in dashboard [:dashboard/store-info :store/backend])))
        (is (= 0 (get-in dashboard
                         [:dashboard/store-info :databook/revision-count]))))
      (testing "invalid transit body returns error map"
        (let [client (HttpClient/newHttpClient)
              request (-> (HttpRequest/newBuilder
                           (URI/create (str "http://localhost:" port "/api/eql")))
                          (.header "Content-Type" "application/transit+json")
                          (.POST (HttpRequest$BodyPublishers/ofString
                                  "not transit"
                                  StandardCharsets/UTF_8))
                          (.build))
              response (.send client request
                              (HttpResponse$BodyHandlers/ofString))]
          (is (= 500 (.statusCode response)))
          (is (contains? (transit-read (.body response)) :error))))
      (finally
        (system/stop! system)))))

(deftest eql-endpoint-handles-save-finding-review-mutation
  (let [system (system/start! {:port 0})
        port (get-in system [:fact-contract/web/server :port])
        finding-id "9001|:forensics/period-end-manual-je|pattern-v1"]
    (try
      (let [{:keys [status body]}
            (post-transit
             port
             [(list 'fact-contract.ui.core/save-finding-review
                    {:finding-id finding-id
                     :reviewer "advisor"
                     :conclusion "open-item"
                     :management-response "Support promised"
                     :reviewed-at "2026-12-31T01:00:00Z"
                     :review-id "web-eql-review-1"})])]
        (is (= 200 status))
        (is (= {} body)))
      (let [{:keys [status body]} (post-transit port eql-query)
            dashboard (get-in body [:dashboard])
            finding (first (filter #(= finding-id (:finding/id %))
                                   (get-in dashboard
                                           [:dashboard/databook :databook/findings])))]
        (is (= 200 status))
        (is (= :answered (:finding/status finding))))
      (finally
        (system/stop! system)))))

(deftest eql-endpoint-works-with-datomic-store
  (let [system (system/start!
                {:port 0
                 :store-backend :datomic
                 :datomic {:server-type :datomic-local
                           :system "fact-contract-eql-test"
                           :storage-dir :mem
                           :db-name (str "eql-" (System/nanoTime))}})
        port (get-in system [:fact-contract/web/server :port])
        finding-id "7001|:forensics/post-period-credit-memo|pattern-v1"]
    (try
      (let [{:keys [status body]}
            (post-transit
             port
             [(list 'fact-contract.ui.core/save-finding-review
                    {:finding-id finding-id
                     :reviewer "datomic-advisor"
                     :conclusion "exception"
                     :management-response "Confirmed cutoff issue"
                     :reviewed-at "2026-12-31T02:00:00Z"
                     :review-id "web-eql-datomic-review"})])]
        (is (= 200 status))
        (is (= {} body)))
      (let [{:keys [status body]} (post-transit port eql-query)
            dashboard (get-in body [:dashboard])
            finding (first (filter #(= finding-id (:finding/id %))
                                   (get-in dashboard
                                           [:dashboard/databook :databook/findings])))]
        (is (= 200 status))
        (is (= "datomic"
               (get-in dashboard [:dashboard/store-info :store/backend])))
        (is (= 1 (get-in dashboard [:dashboard/store-info :databook/revision-count])))
        (is (= :confirmed (:finding/status finding))))
      (finally
        (system/stop! system)))))
