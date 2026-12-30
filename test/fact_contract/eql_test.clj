(ns fact-contract.eql-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.core.finding-review :as finding-review]
   [fact-contract.demo.fixture-databook :as fixture]
   [fact-contract.eql :as eql]
   [fact-contract.store.finding-review :as review-store]))

(defn- dashboard-query []
  [{:dashboard
    [{:dashboard/databook
      [:databook/id :databook/title :databook/mode
       :databook/counts :databook/figures
       :databook/proof-of-cash :databook/drill-trees
       {:databook/claims [:claim/id :claim/label]}
       {:databook/reviews [:review/id :review/status]}
       {:databook/findings
        [:finding/id :finding/type :finding/status
         {:finding/reviews
          [:finding-review/id :finding-review/reviewer
           :finding-review/conclusion :finding-review/status
           :finding-review/finding-status
           :finding-review/management-response
           :finding-review/reviewed-evidence-hashes]}]}]}
     {:dashboard/store-info [:store/backend :databook/id
                      :databook/revision-count]}
     {:dashboard/store-history [:store/backend :databook/revision-count
                         {:databook/revisions
                          [:databook/revision-id :databook/title]}]}]}])

(deftest dashboard-eql-query-resolves-normalized-shape
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        response (eql/execute {:databook databook :store store}
                              (dashboard-query))
        dashboard (get-in response [:body :dashboard])
        findings (get-in dashboard [:dashboard/databook :databook/findings])]
    (is (= 200 (:status response)))
    (is (= "fixture-databook" (get-in dashboard [:dashboard/databook :databook/id])))
    (is (= "Fact Contract Fixture Data Book"
           (get-in dashboard [:dashboard/databook :databook/title])))
    (is (= 5 (get-in dashboard [:dashboard/databook :databook/counts :findings])))
    (is (= 5 (count findings)))
    (is (every? #(= :open (:finding/status %)) findings))
    (is (every? #(empty? (:finding/reviews %)) findings))
    (is (= "memory" (get-in dashboard [:dashboard/store-info :store/backend])))
    (is (= 0 (get-in dashboard [:dashboard/store-info :databook/revision-count])))
    (is (= [] (get-in dashboard [:dashboard/store-history :databook/revisions])))))

(deftest dashboard-eql-attaches-review-history-and-effective-status
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        finding (first (:databook/findings databook))
        review (finding-review/finding-review
                {:id "eql-review-1"
                 :finding-id (:finding/id finding)
                 :reviewer "advisor"
                 :management-response "Support promised"
                 :conclusion :open-item
                 :reviewed-evidence-hashes (finding-review/evidence-hashes finding)
                 :reviewed-at "2026-12-31T00:00:00Z"})
        _ (review-store/put-review! store review)
        response (eql/execute {:databook databook :store store}
                              (dashboard-query))
        dashboard (get-in response [:body :dashboard])
        updated-finding (first (filter #(= (:finding/id finding) (:finding/id %))
                                      (get-in dashboard
                                              [:dashboard/databook :databook/findings])))
        history (:finding/reviews updated-finding)
        first-review (first history)]
    (is (= :answered (:finding/status updated-finding)))
    (is (= 1 (count history)))
    (is (= "eql-review-1" (:finding-review/id first-review)))
    (is (= :current (:finding-review/status first-review)))
    (is (= :answered (:finding-review/finding-status first-review)))
    (is (= "Support promised" (:finding-review/management-response first-review)))
    (is (= (finding-review/evidence-hashes finding)
           (:finding-review/reviewed-evidence-hashes first-review)))))

(deftest dashboard-eql-omits-unknown-root-keys
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        response (eql/execute {:databook databook :store store}
                              [{:dashboard [{:dashboard/not-there [:a/b]}]}])]
    (is (= 200 (:status response)))
    (is (= {} (get-in response [:body :dashboard])))))

(deftest save-finding-review-mutation-updates-dashboard
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        finding (first (:databook/findings databook))
        finding-id (:finding/id finding)
        response (eql/execute
                  {:databook databook :store store}
                  [(list 'fact-contract.ui.core/save-finding-review
                         {:finding-id finding-id
                          :reviewer "advisor"
                          :conclusion "open-item"
                          :management-response "Support promised"
                          :reviewed-at "2026-12-31T00:00:00Z"
                          :review-id "eql-mutation-review"})])
        dashboard (get-in (eql/execute {:databook databook :store store}
                                       (dashboard-query))
                          [:body :dashboard])
        updated-finding (first (filter #(= finding-id (:finding/id %))
                                      (get-in dashboard
                                              [:dashboard/databook :databook/findings])))
        review (first (:finding/reviews updated-finding))]
    (is (= 200 (:status response)))
    (is (= {} (:body response)))
    (is (= 1 (count (review-store/all-reviews store))))
    (is (= :answered (:finding/status updated-finding)))
    (is (= "eql-mutation-review" (:finding-review/id review)))
    (is (= :current (:finding-review/status review)))
    (is (= "Support promised" (:finding-review/management-response review)))))

(deftest save-finding-review-mutation-rejects-unknown-finding
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        response (eql/execute
                  {:databook databook :store store}
                  [(list 'fact-contract.ui.core/save-finding-review
                         {:finding-id "missing"
                          :reviewer "advisor"
                          :conclusion "exception"})])]
    (is (= 404 (:status response)))
    (is (= {:error "finding not found"} (:body response)))
    (is (empty? (review-store/all-reviews store)))))

(deftest dashboard-eql-exposes-stated-and-refused-figures
  (let [databook (fixture/fixture-databook)
        store (review-store/memory-store)
        response (eql/execute {:databook databook :store store}
                              [{:dashboard
                                [{:dashboard/databook
                                  [:databook/counts :databook/figures]}]}])
        data (get-in response [:body :dashboard :dashboard/databook])
        figures (:databook/figures data)
        refused (first (filter #(= :refused (:figure/status %)) figures))
        stated (first (filter #(= :stated (:figure/status %)) figures))]
    (is (= 200 (:status response)))
    (is (= 2 (get-in data [:databook/counts :figures])))
    (is (= 1 (get-in data [:databook/counts :refused-figures])))
    (is (= :no-provenance (:figure/reason refused)))
    (is (= ["demo-invoice-1003"] (:figure/missing-entry-ids refused)))
    (is (not (contains? refused :figure/amount)))
    (is (= :stated (:figure/status stated)))
    (is (some? (:figure/amount stated)))))
