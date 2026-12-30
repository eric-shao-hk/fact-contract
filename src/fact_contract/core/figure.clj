(ns fact-contract.core.figure
  "Refusal-aware figure contract.

  A figure is the sum of its contributing entries, or it is refused. It never
  silently drops entries lacking provenance and never returns zero for an
  empty contribution set. The public shape is a tagged map with two disjoint
  branches (`:stated` and `:refused`); `stated-figure` and `refused-figure` are
  the only constructors."

  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as str]
   [fact-contract.core.claim :as claim]
   [fact-contract.core.scope :as scope]))

(defn- exact-keys?
  [expected-keys]
  (fn [m]
    (and (map? m) (= expected-keys (set (keys m))))))

;; ==========
;; Specs

(s/def :figure/id (s/and string? not-empty))
(s/def :figure/label (s/and string? not-empty))
(s/def :figure/scope ::scope/scope)
(s/def :figure/status #{:stated :refused})

(s/def :figure/amount number?)
(s/def :figure/entries (s/and int? pos?))
(s/def :figure/evidence-version
  (s/coll-of (s/and string? not-empty) :kind set? :min-count 1))

(s/def :figure/reason #{:no-provenance :no-entries})
(s/def :figure/of (s/and int? (complement neg?)))
(s/def :figure/missing-entry-ids
  (s/coll-of (s/and string? not-empty) :kind vector?))
(s/def :figure/message (s/and string? not-empty))

(s/def ::input-entry
  (s/and (s/keys :req [:entry/id :entry/amount]
                 :opt [:entry/evidence-ref])
         (fn [entry]
           (let [ref (:entry/evidence-ref entry)]
             (or (nil? ref)
                 (s/valid? ::claim/evidence-ref ref))))))

(s/def ::figure-input
  (s/and (s/keys :req [:figure/id
                       :figure/label
                       :figure/scope
                       :figure/contributions])
         (fn [input]
           (let [entries (:figure/contributions input)]
             (and (sequential? entries)
                  (every? map? entries))))
         (exact-keys? #{:figure/id
                        :figure/label
                        :figure/scope
                        :figure/contributions})))

(def ^:private stated-keys
  #{:figure/id
    :figure/label
    :figure/scope
    :figure/status
    :figure/amount
    :figure/entries
    :figure/evidence-version})

(def ^:private refused-keys
  #{:figure/id
    :figure/label
    :figure/scope
    :figure/status
    :figure/reason
    :figure/of
    :figure/missing-entry-ids
    :figure/message})

(s/def ::stated-figure
  (s/and (s/keys :req [:figure/id
                       :figure/label
                       :figure/scope
                       :figure/status
                       :figure/amount
                       :figure/entries
                       :figure/evidence-version])
         (fn [figure] (= :stated (:figure/status figure)))
         (exact-keys? stated-keys)))

(s/def ::refused-figure
  (s/and (s/keys :req [:figure/id
                       :figure/label
                       :figure/scope
                       :figure/status
                       :figure/reason
                       :figure/of
                       :figure/missing-entry-ids
                       :figure/message])
         (fn [figure] (= :refused (:figure/status figure)))
         (exact-keys? refused-keys)))

(s/def ::figure
  (s/or :stated ::stated-figure
        :refused ::refused-figure))

;; ==========
;; Validation helpers

(defn- invalid!
  [message data]
  (throw (ex-info message data)))

(defn- ensure-valid!
  [spec value label]
  (when-not (s/valid? spec value)
    (invalid! (str "Invalid " label)
              {:spec spec
               :value value
               :explain (s/explain-data spec value)}))
  value)

(defn- base
  [input]
  {:figure/id (:figure/id input)
   :figure/label (:figure/label input)
   :figure/scope (:figure/scope input)})

;; ==========
;; Constructors

(defn stated-figure
  "Construct a valid stated figure. Refused-only fields are not allowed."
  [input]
  (ensure-valid!
   ::stated-figure
   (assoc input :figure/status :stated)
   "stated figure"))

(defn refused-figure
  "Construct a valid refused figure. An amount is not allowed."
  [input]
  (ensure-valid!
   ::refused-figure
   (assoc input :figure/status :refused)
   "refused figure"))

(defn stated?
  [figure]
  (= :stated (:figure/status figure)))

(defn refused?
  [figure]
  (= :refused (:figure/status figure)))

;; ==========
;; Entry validation and evaluation

(defn- ensure-entry!
  [entry]
  (when-not (map? entry)
    (invalid! "Figure entry must be a map" {:entry entry}))
  (let [id (:entry/id entry)
        amount (:entry/amount entry)
        ref (:entry/evidence-ref entry)]
    (when-not (and (string? id) (not-empty id))
      (invalid! "Figure entry requires a non-empty :entry/id"
                {:entry entry}))
    (when-not (number? amount)
      (invalid! "Figure entry amount must be numeric"
                {:entry entry}))
    (when (and (some? ref) (not (s/valid? ::claim/evidence-ref ref)))
      (invalid! "Figure entry evidence-ref is invalid"
                {:entry entry
                 :explain (s/explain-data ::claim/evidence-ref ref)})))
  entry)

(defn- ensure-entries!
  [entries]
  (let [entries (mapv ensure-entry! entries)
        ids (mapv :entry/id entries)]
    (when-not (= (count ids) (count (distinct ids)))
      (invalid! "Figure entries must have unique :entry/id values"
                {:entry-ids ids}))
    entries))

(defn- missing-entry-ids
  [entries]
  (->> entries
       (filter #(nil? (:entry/evidence-ref %)))
       (mapv :entry/id)))

(defn- evidence-version
  [entries]
  (set (map #(get-in % [:entry/evidence-ref :evidence/content-hash])
            entries)))

(defn figure
  "Evaluate a figure from its contributing entries.

  - All entries carry provenance => stated figure with exact sum and count.
  - Any entry lacks provenance => refused figure with missing entry ids; no
    amount key is present.
  - No entries => refused figure (`:no-entries`), never zero.
  - Malformed entries or duplicate ids are rejected as invalid input."
  [input]
  (ensure-valid! ::figure-input input "figure input")
  (let [entries (ensure-entries! (:figure/contributions input))
        base (base input)
        missing (missing-entry-ids entries)
        total (count entries)]
    (cond
      (zero? total)
      (refused-figure
       (assoc base
              :figure/reason :no-entries
              :figure/of 0
              :figure/missing-entry-ids []
              :figure/message
              "Figure cannot be stated: there are no contributing entries."))

      (seq missing)
      (refused-figure
       (assoc base
              :figure/reason :no-provenance
              :figure/of total
              :figure/missing-entry-ids missing
              :figure/message
              (str "Figure cannot be stated: "
                   (count missing) " of " total
                   " entries have no provenance ("
                   (str/join ", " missing) ").")))

      :else
      (stated-figure
       (assoc base
              :figure/amount (reduce + 0M
                                     (map #(bigdec (:entry/amount %)) entries))
              :figure/entries total
              :figure/evidence-version (evidence-version entries))))))
