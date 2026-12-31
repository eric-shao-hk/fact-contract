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

(deftest fixture-databook-includes-stated-and-refused-figures
  (let [databook (fixture-databook/fixture-databook)
        figures (:databook/figures databook)
        refused (first (filter #(= :refused (:figure/status %)) figures))
        stated (first (filter #(= :stated (:figure/status %)) figures))]
    (is (= 2 (get-in databook [:databook/counts :figures])))
    (is (= 1 (get-in databook [:databook/counts :refused-figures])))
    (is (= :refused (:figure/status refused)))
    (is (= :no-provenance (:figure/reason refused)))
    (is (= ["demo-invoice-1003"] (:figure/missing-entry-ids refused)))
    (is (= 3 (:figure/of refused)))
    (is (not (contains? refused :figure/amount)))
    (is (= :stated (:figure/status stated)))
    (is (= 2000.00M (:figure/amount stated)))
    (is (= 5 (:figure/entries stated)))
    (is (set? (:figure/evidence-version stated)))))

(deftest fixture-databook-includes-two-statement-figure-drill-trees
  (let [databook (fixture-databook/fixture-databook)
        trees (:databook/drill-trees databook)
        cash-tree (first (filter #(= "demo-cash-rollup" (:drill/tree-id %)) trees))
        revenue-tree (first (filter #(= "demo-revenue-rollup" (:drill/tree-id %)) trees))
        revenue-root (:drill/root revenue-tree)
        invoice-children (:drill/children revenue-root)]
    (is (= 2 (count trees)))
    (is (= "demo-cash-stated" (:drill/figure-id cash-tree)))
    (is (= "demo-revenue-refused" (:drill/figure-id revenue-tree)))
    (is (= "unknown"
           (name (get-in revenue-tree [:drill/check-report :check-report/outcome]))))
    (is (= "unknown" (name (:drill/status revenue-root))))
    (is (= ["demo-invoice-1001" "demo-invoice-1002" "demo-invoice-1003"]
           (mapv :drill/claim-id invoice-children)))
    (is (= ["supported" "supported" "unknown"]
           (mapv (comp name :drill/status) invoice-children)))
    (is (nil? (:drill/value (last invoice-children))))
    (is (empty? (:drill/evidence-refs (last invoice-children))))
    (is (seq (:drill/evidence-refs (first invoice-children))))))

(deftest fixture-databook-includes-plaid-bank-corroboration-for-cash
  (let [databook (fixture-databook/fixture-databook)
        claims (:databook/claims databook)
        poc (:databook/proof-of-cash databook)
        bank-accounts (:proof-of-cash/bank-accounts poc)]
    (is (= ["demo-qbo-checking-balance"
            "demo-plaid-checking-balance"
            "demo-plaid-savings-balance"]
           (mapv :claim/id claims)))
    (is (= 2000.00M (:proof-of-cash/book-closing poc)))
    (is (= 2100.00M (:proof-of-cash/bank-closing poc)))
    (is (= "passed" (name (:proof-of-cash/outcome poc))))
    (is (= ["plaid-checking-1" "plaid-savings-1"]
           (mapv :bank-account/id bank-accounts)))
    (is (= [1300.00M 800.00M]
           (mapv :bank-account/current bank-accounts)))
    (is (every? #(= :bank (get-in % [:bank-account/evidence-ref
                                     :evidence/source]))
                bank-accounts))
    (is (every? #(= :external (get-in % [:bank-account/evidence-ref
                                         :evidence/source-tier]))
                bank-accounts))))

(deftest fixture-databook-includes-revenue-cutoff-warning
  (let [databook (fixture-databook/fixture-databook)
        warnings (:databook/cutoff-warnings databook)
        warning (first warnings)]
    (is (= 1 (count warnings)))
    (is (= "demo-revenue-refused" (:cutoff-warning/figure-id warning)))
    (is (= "demo-invoice-1003" (:cutoff-warning/entry-id warning)))
    (is (= :cut-off (:cutoff-warning/assertion warning)))
    (is (= :missing-support (:cutoff-warning/status warning)))
    (is (re-find #"delivery|acceptance|service" (:cutoff-warning/message warning)))
    (is (re-find #"earned before" (:cutoff-warning/question warning)))))
