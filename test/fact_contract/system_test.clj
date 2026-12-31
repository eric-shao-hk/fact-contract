(ns fact-contract.system-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.store.finding-review :as review-store]
   [fact-contract.system :as system])
  (:import
   (java.net URI)
   (java.net.http HttpClient HttpClient$Redirect HttpRequest HttpResponse$BodyHandlers)))

(deftest fixture-demo-system-starts-and-serves-databook
  (let [system (system/start! {:port 0})
        port (get-in system [:fact-contract/web/server :port])]
    (try
      (testing "API returns the fixture data book"
        (let [body (slurp (str "http://localhost:" port "/api/databook"))
              data (json/parse-string body true)]
          (is (= "Fact Contract Fixture Data Book" (:databook/title data)))
          (is (= "fixture" (name (:databook/mode data))))
          (is (true? (:databook/synthetic data)))
          (is (= 3 (get-in data [:databook/counts :claims])))
          (is (= 5 (get-in data [:databook/counts :findings])))
          (is (= 2 (get-in data [:databook/counts :reviews])))
          (is (= "current"
                 (:review/status (first (:databook/reviews data)))))
          (is (= "passed" (name (get-in data [:databook/proof-of-cash
                                              :proof-of-cash/outcome]))))
          (is (= 2 (get-in data [:databook/counts :figures])))
          (is (= 1 (get-in data [:databook/counts :refused-figures])))
          (let [refused (first (filter #(= "refused" (:figure/status %))
                                       (:databook/figures data)))]
            (is (= "no-provenance" (:figure/reason refused)))
            (is (= ["demo-invoice-1003"] (:figure/missing-entry-ids refused)))
            (is (not (contains? refused :figure/amount))))
          (is (= #{"period-end-round-manual-je"
                   "revenue-ar-cash-divergence"
                   "post-period-credit-memo"
                   "period-end-invoice-uncollected"}
                 (set (map (comp name :finding/type)
                           (:databook/findings data)))))))
      (testing "Root redirects to the Fulcro UI"
        (let [client (-> (HttpClient/newBuilder)
                         (.followRedirects HttpClient$Redirect/NEVER)
                         (.build))
              request (-> (HttpRequest/newBuilder
                           (URI/create (str "http://localhost:" port "/")))
                          (.GET)
                          (.build))
              response (.send client request
                              (HttpResponse$BodyHandlers/ofString))]
          (is (= 302 (.statusCode response)))
          (is (= "/fulcro"
                 (first (seq (.allValues (.headers response) "location")))))))
      (testing "Classic page remains available at /classic"
        (is (re-find #"Fact Contract Fixture Data Book"
                     (slurp (str "http://localhost:" port "/classic")))))
      (testing "Fulcro shell page is served"
        (is (re-find #"Fulcro UI"
                     (slurp (str "http://localhost:" port "/fulcro")))))
      (finally
        (system/stop! system)))))

(deftest datomic-backed-system-persists-fixture-databook
  (let [system (system/start!
                {:port 0
                 :store-backend :datomic
                 :datomic {:server-type :datomic-local
                           :system "fact-contract-system-test"
                           :storage-dir :mem
                           :db-name (str "system-" (System/nanoTime))}})
        store (:fact-contract/finding-review-store system)]
    (try
      (testing "startup stores the fixture databook revision in Datomic"
        (is (= :datomic (review-store/backend store)))
        (let [history (review-store/databook-history store "fixture-databook")]
          (is (= 1 (count history)))
          (is (= "Fact Contract Fixture Data Book"
                 (get-in (first history) [:databook :databook/title])))
          (is (= 5 (get-in (first history)
                           [:databook :databook/counts :findings])))))
      (finally
        (system/stop! system)))))

(deftest demo-options-default-to-memory-and-allow-datomic
  (is (= {:port 8080 :store-backend :memory} (system/demo-options [])))
  (is (= {:port 9090 :store-backend :memory} (system/demo-options ["9090"])))
  (let [opts (system/demo-options ["8081" "datomic"])]
    (is (= 8081 (:port opts)))
    (is (= :datomic (:store-backend opts)))
    (is (= "fact-contract-demo" (get-in opts [:datomic :db-name])))
    (is (= :datomic-local (get-in opts [:datomic :server-type])))))
