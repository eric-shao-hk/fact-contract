(ns fact-contract.infra.plaid.token-store
  "Local Plaid access-token storage outside the repository.

  Access tokens are stored as EDN with owner-only permissions; error data never
  includes token values."
  (:require
   [clojure.edn :as edn])
  (:import
   (java.nio.file CopyOption Files Paths StandardCopyOption)
   (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(defn- to-path
  [path]
  (.toAbsolutePath (Paths/get (str path) (make-array String 0))))

(defn- set-owner-only!
  [^java.nio.file.Path path]
  (try
    (Files/setPosixFilePermissions
     path
     (PosixFilePermissions/fromString "rw-------"))
    (catch UnsupportedOperationException _
      nil)))

(defn read-token
  "Read {:access-token ... :item-id ...} from a Plaid token EDN file."
  [token-path]
  (let [path (to-path token-path)]
    (when-not (Files/exists path (make-array java.nio.file.LinkOption 0))
      (throw (ex-info "Plaid token file does not exist" {:path (str path)})))
    (let [data (try
                 (edn/read-string (slurp (str path)))
                 (catch Exception _
                   (throw (ex-info "Plaid token file is not valid EDN"
                                   {:path (str path)}))))]
      (when-not (and (string? (:access-token data)) (not-empty (:access-token data)))
        (throw (ex-info "Plaid token file has no valid :access-token"
                        {:path (str path)})))
      (when-not (and (string? (:item-id data)) (not-empty (:item-id data)))
        (throw (ex-info "Plaid token file has no valid :item-id"
                        {:path (str path)})))
      (select-keys data [:access-token :item-id]))))

(defn write-token!
  "Atomically write {:access-token ... :item-id ...} with owner-only
  permissions when supported."
  [token-path access-token item-id]
  (when-not (and (string? access-token) (not-empty access-token))
    (throw (ex-info "Refusing to write an empty Plaid access token" {})))
  (when-not (and (string? item-id) (not-empty item-id))
    (throw (ex-info "Refusing to write an empty Plaid item id" {})))
  (let [path (to-path token-path)
        parent (.getParent path)]
    (Files/createDirectories parent (make-array FileAttribute 0))
    (let [temp (Files/createTempFile parent ".plaid-token-" ".tmp"
                                     (make-array FileAttribute 0))]
      (try
        (spit (str temp)
              (str (pr-str {:access-token access-token :item-id item-id}) "\n"))
        (set-owner-only! temp)
        (Files/move temp path
                    (into-array CopyOption
                                [StandardCopyOption/ATOMIC_MOVE
                                 StandardCopyOption/REPLACE_EXISTING]))
        (finally
          (Files/deleteIfExists temp)))))
  {:access-token access-token :item-id item-id})
