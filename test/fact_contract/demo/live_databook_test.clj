(ns fact-contract.demo.live-databook-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is]]
   [fact-contract.demo.live-databook :as live-databook]))

(defn- fixture [name]
  (-> (io/resource (str "fixtures/" name)) slurp edn/read-string))

(deftest build-live-databook-from-fixture-snapshots
  (let [databook (live-databook/build-live-databook
                  {:trial-balance (fixture "qbo-trial-balance.edn")
                   :journal-entries (fixture "qbo-journal-entries.edn")
                   :invoices (fixture "qbo-invoices.edn")
                   :payments (fixture "qbo-payments.edn")
                   :credit-memos (fixture "qbo-credit-memos.edn")
                   :plaid-accounts (fixture "plaid-accounts.edn")
                   :plaid-transactions (fixture "plaid-transactions.edn")}
                  {:period-end "2026-11-30"})
        finding-types (set (map :finding/type (:databook/findings databook)))]
    (is (= :sandbox-live (:databook/mode databook)))
    (is (= 5 (get-in databook [:databook/counts :claims])))
    (is (= 3 (get-in databook [:databook/counts :findings])))
    (is (= #{"live-qbo-account-35"
             "live-qbo-account-36"
             "live-qbo-account-40"
             "live-plaid-plaid-checking-1"
             "live-plaid-plaid-savings-1"}
           (set (map :claim/id (:databook/claims databook)))))
    (is (= #{:period-end-round-manual-je
             :post-period-credit-memo
             :period-end-invoice-uncollected}
           finding-types))
    (is (= :not-built (get-in databook [:databook/proof-of-cash
                                       :proof-of-cash/status])))
    (is (= 3 (get-in databook [:databook/sources :qbo/trial-balance :rows])))
    (is (= 2 (get-in databook [:databook/sources :plaid/accounts :rows])))))
