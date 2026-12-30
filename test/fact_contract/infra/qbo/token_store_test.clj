(ns fact-contract.infra.qbo.token-store-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fact-contract.infra.qbo.token-store :as token-store])
  (:import
   (java.nio.file Files)
   (java.nio.file.attribute FileAttribute)))

(defn- temp-token-dir []
  (.toFile (Files/createTempDirectory "qbo-token-test"
                                      (make-array FileAttribute 0))))

(deftest token-file-roundtrip
  (let [dir (temp-token-dir)
        token-path (str dir "/qbo-token.edn")]
    (testing "missing file is explicit"
      (is (thrown? clojure.lang.ExceptionInfo
                   (token-store/read-refresh-token token-path))))
    (token-store/write-refresh-token! token-path "refresh-1")
    (is (= "refresh-1" (token-store/read-refresh-token token-path)))
    (is (= (str dir "/qbo-token.lock")
           (token-store/token-lock-path token-path)))))

(deftest rotate-refresh-token-persists-new-token
  (let [dir (temp-token-dir)
        token-path (str dir "/qbo-token.edn")
        _ (token-store/write-refresh-token! token-path "refresh-1")
        response (token-store/rotate-refresh-token!
                  token-path
                  (fn [current]
                    (is (= "refresh-1" current))
                    {:access-token "access-2"
                     :refresh-token "refresh-2"
                     :expires-in 3600}))]
    (is (= "access-2" (:access-token response)))
    (is (= "refresh-2" (:refresh-token response)))
    (is (= "refresh-2" (token-store/read-refresh-token token-path)))))

(deftest rotate-refresh-token-does-not-overwrite-on-invalid-response
  (let [dir (temp-token-dir)
        token-path (str dir "/qbo-token.edn")
        _ (token-store/write-refresh-token! token-path "refresh-1")]
    (is (thrown? clojure.lang.ExceptionInfo
                 (token-store/rotate-refresh-token!
                  token-path
                  (fn [current]
                    (is (= "refresh-1" current))
                    {:access-token "access-only"}))))
    (is (= "refresh-1" (token-store/read-refresh-token token-path)))))

(deftest token-file-rejects-malformed-content
  (let [dir (temp-token-dir)
        token-path (str dir "/qbo-token.edn")]
    (spit token-path "{:wrong-key 1}")
    (is (thrown? clojure.lang.ExceptionInfo
                 (token-store/read-refresh-token token-path)))
    (spit token-path "not edn")
    (is (thrown? clojure.lang.ExceptionInfo
                 (token-store/read-refresh-token token-path)))))
