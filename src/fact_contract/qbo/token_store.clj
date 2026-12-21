(ns fact-contract.qbo.token-store
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io])
  (:import
   (java.nio.file Files)
   (java.nio.file.attribute PosixFilePermissions)))

(defn read-token-store
  "Read token store EDN. Returns {} if missing or empty."
  [path]
  (let [f (io/file path)]
    (if (and (.exists f) (pos? (.length f)))
      (edn/read-string (slurp f))
      {})))

(defn- restrict-permissions! [f]
  (try
    (Files/setPosixFilePermissions
     (.toPath f)
     (PosixFilePermissions/fromString "rw-------"))
    (catch UnsupportedOperationException _ nil)))

(defn write-token-store!
  "Write token store EDN and restrict permissions to owner read/write."
  [path token-store]
  (let [f (io/file path)]
    (when-let [parent (.getParentFile f)]
      (.mkdirs parent))
    (spit f (pr-str token-store))
    (restrict-permissions! f)
    token-store))

(defn file-token-store [path]
  {:get-tokens
   (fn [] (read-token-store path))

   :save-tokens!
   (fn [token-store] (write-token-store! path token-store))})

(defn atom-token-store [a]
  {:get-tokens
   (fn [] @a)

   :save-tokens!
   (fn [token-store] (reset! a token-store))})
