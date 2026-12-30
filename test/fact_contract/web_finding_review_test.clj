(ns fact-contract.web-finding-review-test
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [fact-contract.system :as system])
  (:import
   (java.net URI)
   (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
                    HttpResponse$BodyHandlers)
   (java.nio.charset StandardCharsets)))

(defn- http-request
  [port method path body]
  (let [client (HttpClient/newHttpClient)
        builder (-> (HttpRequest/newBuilder
                     (URI/create (str "http://localhost:" port path)))
                    (.header "Content-Type" "application/json")
                    (.header "Accept" "application/json"))
        request (if (= "POST" method)
                  (-> builder
                      (.POST (HttpRequest$BodyPublishers/ofString
                              (json/generate-string body)
                              StandardCharsets/UTF_8))
                      (.build))
                  (-> builder (.GET) (.build)))
        response (.send client request (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode response)
     :body (json/parse-string (.body response) true)}))

(deftest finding-review-api-records-and-lists-reviews
  (let [system (system/start! {:port 0})
        port (get-in system [:fact-contract/web/server :port])]
    (try
      (let [databook (:body (http-request port "GET" "/api/databook" nil))
            finding (first (:databook/findings databook))
            finding-id (:finding/id finding)
            evidence-ref (first (:finding/evidence-refs finding))
            created (http-request
                     port "POST" "/api/finding-reviews"
                     {:finding-id finding-id
                      :reviewer "demo-advisor"
                      :management-response "We will review support."
                      :response-evidence-refs [evidence-ref]
                      :conclusion "open-item"
                      :reviewed-at "2026-12-30T00:00:00Z"
                      :review-id "review-1"})]
        (is (= 201 (:status created)))
        (is (= "current"
               (get-in created [:body :finding-review/status])))
        (is (= "review-1"
               (get-in created [:body :finding-review :finding-review/id])))
        (is (= finding-id
               (get-in created [:body :finding-review :finding-review/finding-id])))
        (is (= "open-item"
               (get-in created [:body :finding-review :finding-review/conclusion])))
        (is (= "We will review support."
               (get-in created [:body :finding-review
                                :finding-review/management-response])))
        (let [second (http-request
                      port "POST" "/api/finding-reviews"
                      {:finding-id finding-id
                       :reviewer "demo-advisor"
                       :management-response "Confirmed issue."
                       :conclusion "exception"
                       :reviewed-at "2026-12-30T01:00:00Z"
                       :review-id "review-2"})]
          (is (= 201 (:status second)))
          (is (= "confirmed"
                 (get-in second [:body :finding-review/finding-status]))))
        (let [listed (:body (http-request port "GET" "/api/finding-reviews" nil))
              updated-db (:body (http-request port "GET" "/api/databook" nil))]
          (is (= 2 (count (:finding-reviews listed))))
          (is (= ["review-1" "review-2"]
                 (mapv #(get-in % [:finding-review :finding-review/id])
                       (:finding-reviews listed))))
          (is (= 2 (count (:databook/finding-reviews updated-db))))
          (is (= "confirmed"
                 (:finding/status
                  (first (filter #(= finding-id (:finding/id %))
                                 (:databook/findings updated-db)))))))
        (testing "unknown finding returns 404"
          (is (= 404 (:status (http-request
                               port "POST" "/api/finding-reviews"
                               {:finding-id "missing"
                                :reviewer "demo-advisor"
                                :conclusion "exception"})))))
        (testing "invalid conclusion returns 400"
          (is (= 400 (:status (http-request
                               port "POST" "/api/finding-reviews"
                               {:finding-id finding-id
                                :reviewer "demo-advisor"
                                :conclusion "invalid"}))))))
      (testing "memory store exposes backend info and empty history"
        (let [info (:body (http-request port "GET" "/api/store/info" nil))
              history (:body (http-request port "GET" "/api/databook/history" nil))]
          (is (= "memory" (:store/backend info)))
          (is (= "fixture-databook" (:databook/id info)))
          (is (= 0 (:databook/revision-count info)))
          (is (= "memory" (:store/backend history)))
          (is (= [] (:databook/revisions history)))))
      (finally
        (system/stop! system)))))

(deftest datomic-backed-finding-review-system-works
  (let [system (system/start!
                {:port 0
                 :store-backend :datomic
                 :datomic {:server-type :datomic-local
                           :system "fact-contract-web-test"
                           :storage-dir :mem
                           :db-name (str "web-" (System/nanoTime))}})
        port (get-in system [:fact-contract/web/server :port])]
    (try
      (let [databook (:body (http-request port "GET" "/api/databook" nil))
            finding (first (:databook/findings databook))
            created (http-request port "POST" "/api/finding-reviews"
                                  {:finding-id (:finding/id finding)
                                   :reviewer "datomic-advisor"
                                   :management-response "Stored in Datomic."
                                   :conclusion "no-exception"
                                   :reviewed-at "2026-12-30T02:00:00Z"
                                   :review-id "datomic-review-1"})
            listed (:body (http-request port "GET" "/api/finding-reviews" nil))]
        (is (= 201 (:status created)))
        (is (= "current" (get-in created [:body :finding-review/status])))
        (is (= "dismissed"
               (get-in created [:body :finding-review/finding-status])))
        (is (= 1 (count (:finding-reviews listed))))
        (is (= "datomic-review-1"
               (get-in listed [:finding-reviews 0 :finding-review
                               :finding-review/id]))))
      (testing "store info and databook history are served from Datomic"
        (let [info (:body (http-request port "GET" "/api/store/info" nil))
              history (:body (http-request port "GET" "/api/databook/history" nil))
              revision (first (:databook/revisions history))]
          (is (= "datomic" (:store/backend info)))
          (is (= 1 (:databook/revision-count info)))
          (is (= 1 (:databook/revision-count history)))
          (is (= "fixture-databook" (:databook/id history)))
          (is (= "Fact Contract Fixture Data Book" (:databook/title revision)))
          (is (= "fixture" (name (:databook/mode revision))))
          (is (= 5 (get-in revision [:databook/counts :findings])))
          (is (string? (:databook/content-hash revision)))
          (is (string? (:databook/stored-at revision)))))
      (finally
        (system/stop! system)))))
