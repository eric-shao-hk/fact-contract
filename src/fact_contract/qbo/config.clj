(ns fact-contract.qbo.config
  (:require [clojure.edn :as edn]))

(defn qbo-config []
  (edn/read-string
   (slurp (str (System/getenv "HOME")
               "/.local/share/fact-contract/qbo.edn"))))

(defn token-file []
  (str (System/getenv "HOME")
       "/.local/share/fact-contract/qbo-token.edn"))
