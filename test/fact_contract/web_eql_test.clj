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
  [{:ui/dashboard
    [{:ui/databook
      [:databook/id :databook/title :databook/mode
       {:databook/findings [:finding/id :finding/status]}]}
     {:ui/store-info [:store/backend :databook/revision-count]}]}])

(deftest eql-endpoint-serves-dashboard-query
  (let [system (system/start! {:port 0})
        port (get-in system [:fact-contract/web/server :port])]
    (try
      (let [{:keys [status body]} (post-transit port eql-query)
            dashboard (get-in body [:ui/dashboard])]
        (is (= 200 status))
        (is (= "fixture-databook"
               (get-in dashboard [:ui/databook :databook/id])))
        (is (= "Fact Contract Fixture Data Book"
               (get-in dashboard [:ui/databook :databook/title])))
        (is (= :fixture (get-in dashboard [:ui/databook :databook/mode])))
        (is (= 5 (count (get-in dashboard
                                [:ui/databook :databook/findings]))))
        (is (= "memory"
               (get-in dashboard [:ui/store-info :store/backend])))
        (is (= 0 (get-in dashboard
                         [:ui/store-info :databook/revision-count]))))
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
