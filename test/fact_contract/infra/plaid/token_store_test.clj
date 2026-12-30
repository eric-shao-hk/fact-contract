(ns fact-contract.infra.plaid.token-store-test
  (:require
   [clojure.test :refer [deftest is]]
   [fact-contract.infra.plaid.token-store :as token-store])
  (:import
   (java.nio.file Files)
   (java.nio.file.attribute FileAttribute)))

(deftest plaid-token-store-roundtrip
  (let [dir (.toFile (Files/createTempDirectory
                      "plaid-token-test"
                      (make-array FileAttribute 0)))
        path (str dir "/plaid-token.edn")]
    (is (thrown? clojure.lang.ExceptionInfo (token-store/read-token path)))
    (token-store/write-token! path "access-1" "item-1")
    (is (= {:access-token "access-1" :item-id "item-1"}
           (token-store/read-token path)))))
