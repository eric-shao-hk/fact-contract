(ns fact-contract.infra.qbo.token-store
  "Local QBO refresh-token storage with atomic rotation.

  QBO refresh tokens rotate: a refresh response returns a new refresh token and
  invalidates the old one. Every rotation therefore runs under an exclusive file
  lock, re-reads the token file, calls the refresh function, and writes the new
  token atomically. Token values are never printed or returned in exceptions."
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str])
  (:import
   (java.nio.channels FileChannel)
   (java.nio.file CopyOption Files Paths StandardCopyOption StandardOpenOption)
   (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(defn token-lock-path
  "Derive the shared lock file path from a token file path."
  [token-path]
  (if (re-find #"\.edn$" token-path)
    (str/replace token-path #"\.edn$" ".lock")
    (str token-path ".lock")))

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

(defn read-refresh-token
  "Read :refresh-token from an EDN token file. Exceptions never include the
  token value."
  [token-path]
  (let [path (to-path token-path)]
    (when-not (Files/exists path (make-array java.nio.file.LinkOption 0))
      (throw (ex-info "QBO token file does not exist" {:path (str path)})))
    (let [raw (slurp (str path))
          data (try
                 (edn/read-string raw)
                 (catch Exception _
                   (throw (ex-info "QBO token file is not valid EDN"
                                   {:path (str path)}))))]
      (if-let [token (:refresh-token data)]
        (if (and (string? token) (not-empty token))
          token
          (throw (ex-info "QBO refresh token is invalid" {:path (str path)})))
        (throw (ex-info "QBO token file has no :refresh-token"
                        {:path (str path)}))))))

(defn write-refresh-token!
  "Atomically write {:refresh-token token} to token-path with owner-only
  permissions when supported."
  [token-path refresh-token]
  (when-not (and (string? refresh-token) (not-empty refresh-token))
    (throw (ex-info "Refusing to write an empty QBO refresh token" {})))
  (let [path (to-path token-path)
        parent (.getParent path)]
    (Files/createDirectories parent (make-array FileAttribute 0))
    (let [temp (Files/createTempFile parent ".qbo-token-" ".tmp"
                                     (make-array FileAttribute 0))]
      (try
        (spit (str temp) (str (pr-str {:refresh-token refresh-token}) "\n"))
        (set-owner-only! temp)
        (Files/move temp path
                    (into-array CopyOption
                                [StandardCopyOption/ATOMIC_MOVE
                                 StandardCopyOption/REPLACE_EXISTING]))
        (finally
          (Files/deleteIfExists temp)))))
  refresh-token)

(defn with-token-lock
  "Run zero-arg function f while holding an exclusive lock on lock-path."
  [lock-path f]
  (let [path (to-path lock-path)
        parent (.getParent path)]
    (Files/createDirectories parent (make-array FileAttribute 0))
    (let [channel (FileChannel/open
                   path
                   (into-array java.nio.file.OpenOption
                               [StandardOpenOption/CREATE
                                StandardOpenOption/WRITE]))]
      (try
        (let [lock (.lock channel)]
          (try
            (f)
            (finally
              (.release lock))))
        (finally
          (.close channel))))))

(defn rotate-refresh-token!
  "Under an exclusive lock, read the current refresh token, call refresh-call
  with it, persist the returned :refresh-token atomically, and return the
  refresh response.

  refresh-call must return a map containing a non-empty string :refresh-token."
  [token-path refresh-call]
  (with-token-lock
    (token-lock-path token-path)
    (fn []
      (let [current (read-refresh-token token-path)
            response (refresh-call current)
            new-token (:refresh-token response)]
        (when-not (and (string? new-token) (not-empty new-token))
          (throw (ex-info "QBO refresh response has no new refresh token"
                          {:response-keys (vec (sort (map str (keys response))))})))
        (write-refresh-token! token-path new-token)
        response))))
