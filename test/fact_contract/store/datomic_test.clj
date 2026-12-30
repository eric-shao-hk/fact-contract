(ns fact-contract.store.datomic-test
  (:require
   [clojure.test :refer [deftest is]]
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.core.fixtures :as fx]
   [fact-contract.store.datomic :as store]))

(defn- open-test-store []
  (store/open {:server-type :datomic-local
               :system "fact-contract-test"
               :storage-dir :mem
               :db-name (str "test-" (System/nanoTime))}))

(deftest databook-revisions-support-as-of-and-history
  (let [{:keys [conn]} (open-test-store)
        v1 {:databook/title "Demo" :databook/mode :fixture
            :databook/synthetic true :databook/version 1}
        v2 (assoc v1 :databook/version 2)
        r1 (store/put-databook! conn "demo-databook" v1)
        r2 (store/put-databook! conn "demo-databook" v2)]
    (is (string? (:content-hash r1)))
    (is (number? (:tx-time r1)))
    (is (= v2 (store/get-databook conn "demo-databook")))
    (is (= v1 (store/databook-as-of conn "demo-databook" (:tx-time r1))))
    (is (= [1 2]
           (mapv (comp :databook/version :databook)
                 (store/databook-history conn "demo-databook"))))
    (is (not= (:content-hash r1) (:content-hash r2)))))

(deftest finding-reviews-persist-and-run-in-history
  (let [{:keys [conn]} (open-test-store)
        finding fx/finding
        r1 (finding-review/finding-review
            {:id "db-review-1"
             :finding-id (:finding/id finding)
             :reviewer "advisor"
             :management-response "First response"
             :conclusion :open-item
             :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
             :reviewed-at "2026-12-30T00:00:00Z"})
        r2 (finding-review/finding-review
            {:id "db-review-2"
             :finding-id (:finding/id finding)
             :reviewer "advisor"
             :management-response "Confirmed"
             :conclusion :exception
             :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
             :reviewed-at "2026-12-30T01:00:00Z"})
        tx1 (store/put-finding-review! conn r1)]
    (store/put-finding-review! conn r2)
    (is (= [r1 r2] (store/finding-reviews conn)))
    (is (= [r1] (store/finding-reviews-as-of conn (:tx-time tx1))))))
