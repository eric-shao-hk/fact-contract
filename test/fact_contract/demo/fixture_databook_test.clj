(ns fact-contract.demo.fixture-databook-test
  (:require
   [clojure.test :refer [deftest is]]
   [fact-contract.demo.fixture-databook :as fixture-databook]))

(deftest fixture-databook-includes-current-and-stale-reviews
  (let [databook (fixture-databook/fixture-databook)
        reviews (:databook/reviews databook)]
    (is (= 2 (count reviews)))
    (is (= #{:current :stale}
           (set (map :review/status reviews))))
    (is (= {:current 1 :stale 1 :target-mismatch 0}
           (:databook/review-summary databook)))
    (is (= 2 (get-in databook [:databook/counts :reviews])))))
