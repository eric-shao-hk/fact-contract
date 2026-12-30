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

(deftest fixture-databook-includes-cash-drill-tree
  (let [databook (fixture-databook/fixture-databook)
        tree (first (:databook/drill-trees databook))
        root (:drill/root tree)
        children (:drill/children root)]
    (is (= "demo-cash-rollup" (:drill/tree-id tree)))
    (is (= "passed" (name (get-in tree [:drill/check-report :check-report/outcome]))))
    (is (= "Cash" (:drill/label root)))
    (is (= 2000.00M (:drill/value root)))
    (is (= :composed (:drill/basis-kind root)))
    (is (= :supported (:drill/status root)))
    (is (= ["Checking" "Savings"] (mapv :drill/label children)))
    (is (= 1200.00M (:drill/value (first children))))
    (is (= 3 (count (:drill/children (first children)))))
    (is (every? #(= :evidenced (:drill/basis-kind %))
                (:drill/children (first children))))
    (is (every? #(seq (:drill/evidence-refs %))
                (:drill/children (first children))))))
