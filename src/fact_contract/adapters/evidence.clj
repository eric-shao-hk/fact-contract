(ns fact-contract.adapters.evidence
  "Deterministic helpers for turning raw adapter records into core EvidenceRefs.

  Adapters take a raw snapshot and a record payload; this namespace computes a
  stable content hash and fills the required snapshot identity fields so core
  claims and reviews can bind to the exact evidence version."
  (:require
   [clojure.string :as str]
   [fact-contract.core.claim :as claim])
  (:import
   (java.nio.charset StandardCharsets)
   (java.security MessageDigest)))

(defn canonical-string
  "Return a deterministic string representation of EDN-like data. Map keys and
  set elements are sorted by their printed representation."
  [value]
  (cond
    (map? value)
    (str "{"
         (str/join ","
                   (map (fn [[k v]]
                          (str (pr-str k) ":" (canonical-string v)))
                        (sort-by (comp pr-str key) value)))
         "}")

    (sequential? value)
    (str "[" (str/join "," (map canonical-string value)) "]")

    (set? value)
    (str "#{" (str/join "," (sort (map canonical-string value))) "}")

    :else
    (pr-str value)))

(defn sha-256-hex
  [s]
  (let [digest (MessageDigest/getInstance "SHA-256")
        bytes (.digest digest (.getBytes s StandardCharsets/UTF_8))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) bytes))))

(defn content-hash
  "Compute a deterministic SHA-256 hash for a raw record payload."
  [record]
  (sha-256-hex (canonical-string record)))

(defn evidence-ref
  "Build a core EvidenceRef from snapshot metadata, source coordinates, and the
  raw record payload. The content hash is computed from the record.

  Required input keys: :snapshot (with :captured-at), :source, :source-tier,
  :record-type, :record-id, :record."
  [{:keys [snapshot source source-tier record-type record-id record locator]}]
  (let [snapshot-locator (when-let [snapshot-id (:snapshot-id snapshot)]
                           {:snapshot-id snapshot-id})
        loc (merge locator snapshot-locator)]
    (claim/evidence-ref
     {:source source
      :source-tier source-tier
      :record-type record-type
      :record-id record-id
      :locator (when (seq loc) loc)
      :captured-at (:captured-at snapshot)
      :content-hash (content-hash record)})))
