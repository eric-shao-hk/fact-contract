(ns fact-contract.core.scope
  "Structured claim scope and compatibility checks.

  A scope describes what a claim is about: entity, optional tenant/statement,
  the figure label, a single as-of instant or a from/to period, and optional
  currency/unit. Compatibility ignores the figure label while requiring the
  identity fields to match so arithmetic cannot mix periods or currencies."
  (:require [clojure.spec.alpha :as s]))

(def allowed-keys
  #{:scope/entity
    :scope/tenant
    :scope/statement
    :scope/figure
    :scope/as-of
    :scope/from
    :scope/to
    :scope/currency
    :scope/unit})

(def identity-keys
  [:scope/entity
   :scope/tenant
   :scope/statement
   :scope/as-of
   :scope/from
   :scope/to
   :scope/currency
   :scope/unit])

(s/def :scope/entity (s/and string? not-empty))
(s/def :scope/tenant (s/and string? not-empty))
(s/def :scope/statement keyword?)
(s/def :scope/figure (s/and string? not-empty))
(s/def :scope/as-of (s/and string? not-empty))
(s/def :scope/from (s/and string? not-empty))
(s/def :scope/to (s/and string? not-empty))
(s/def :scope/currency keyword?)
(s/def :scope/unit keyword?)

(defn- valid-time-shape?
  [m]
  (let [as-of? (contains? m :scope/as-of)
        from? (contains? m :scope/from)
        to? (contains? m :scope/to)]
    (or (and as-of? (not from?) (not to?))
        (and (not as-of?) from? to?))))

(defn- closed-keys?
  [m]
  (every? allowed-keys (keys m)))

(s/def ::scope
  (s/and (s/keys :req [:scope/entity]
                 :opt [:scope/tenant
                       :scope/statement
                       :scope/figure
                       :scope/as-of
                       :scope/from
                       :scope/to
                       :scope/currency
                       :scope/unit])
         closed-keys?
         valid-time-shape?))

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn scope
  "Build a valid scope map from :scope/* keys."
  [m]
  (let [clean (into {} (remove (comp nil? val)) m)]
    (when-not (s/valid? ::scope clean)
      (invalid! "Invalid scope"
                {:spec ::scope
                 :value clean
                 :explain (s/explain-data ::scope clean)}))
    clean))

(defn compatible?
  "True when two scopes have identical identity fields (ignoring :scope/figure)."
  [a b]
  (when-not (s/valid? ::scope a)
    (invalid! "Invalid scope" {:spec ::scope :value a :explain (s/explain-data ::scope a)}))
  (when-not (s/valid? ::scope b)
    (invalid! "Invalid scope" {:spec ::scope :value b :explain (s/explain-data ::scope b)}))
  (= (select-keys a identity-keys)
     (select-keys b identity-keys)))

(defn mismatches
  "Return the identity keys whose values differ between two valid scopes."
  [a b]
  (when-not (s/valid? ::scope a)
    (invalid! "Invalid scope" {:spec ::scope :value a :explain (s/explain-data ::scope a)}))
  (when-not (s/valid? ::scope b)
    (invalid! "Invalid scope" {:spec ::scope :value b :explain (s/explain-data ::scope b)}))
  (->> identity-keys
       (filter #(not= (get a %) (get b %)))
       vec))
