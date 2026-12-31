(ns fact-contract.infra.live-databook-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is]]
   [fact-contract.infra.live-databook :as live-databook]
   [fact-contract.infra.plaid.fetch :as plaid-fetch]
   [fact-contract.infra.qbo.fetch :as qbo-fetch]))

(defn- fixture [name]
  (-> (io/resource (str "fixtures/" name)) slurp edn/read-string))

(deftest fetch-live-databook-orchestrates-fetchers
  (let [tb (fixture "qbo-trial-balance.edn")
        je (fixture "qbo-journal-entries.edn")
        inv (fixture "qbo-invoices.edn")
        pay (fixture "qbo-payments.edn")
        cm (fixture "qbo-credit-memos.edn")
        acct (fixture "plaid-accounts.edn")
        txn (fixture "plaid-transactions.edn")]
    (with-redefs [qbo-fetch/fetch-trial-balance-snapshot (fn [_] tb)
                  qbo-fetch/fetch-entity-snapshot
                  (fn [{:keys [entity]}]
                    (case entity
                      "JournalEntry" je
                      "Invoice" inv
                      "Payment" pay
                      "CreditMemo" cm))
                  plaid-fetch/fetch-accounts-snapshot (fn [_] acct)
                  plaid-fetch/fetch-transactions-snapshot (fn [_] txn)]
      (let [databook (live-databook/fetch-live-databook
                      {:qbo-config-path "qbo.edn"
                       :qbo-token-path "qbo-token.edn"
                       :plaid-config-path "plaid.edn"
                       :plaid-token-path "plaid-token.edn"
                       :period-start "2026-11-01"
                       :period-end "2026-11-30"
                       :captured-at "2026-12-30T00:00:00Z"})]
        (is (= :sandbox-live (:databook/mode databook)))
        (is (= 5 (get-in databook [:databook/counts :claims])))
        (is (= 3 (get-in databook [:databook/counts :findings])))))))

(deftest fetch-live-databook-requires-options
  (is (thrown? clojure.lang.ExceptionInfo
               (live-databook/fetch-live-databook {})))
  (is (thrown? clojure.lang.ExceptionInfo
               (live-databook/fetch-live-databook
                {:qbo-config-path "a"
                 :qbo-token-path "b"
                 :plaid-config-path "c"
                 :plaid-token-path "d"
                 :period-start "2026-11-01"}))))
