(ns fact-contract.domain
  (:require
   [clojure.spec.alpha :as s]))

;; Attributes
(s/def ::account-id (s/and string? not-empty))
(s/def ::line-id (s/and string? not-empty))
(s/def ::classification #{:asset :liability :equity :revenue :expense})
(s/def ::posting-type #{:debit :credit})
(s/def ::amount (s/and number? pos?))

;; Data Shapes
;; (Passing validation does not guarantee acceptance.)

(s/def ::account
  (s/keys :req-un [::account-id ::classification]))

(defn- consistent-account-ids [accounts]
  (every? (fn [[id account]] (= id (:account-id account))) accounts))

(s/def ::accounts
  (s/and (s/map-of ::account-id ::account)
         consistent-account-ids))

(s/def ::entry-line
  (s/keys :req-un [::line-id ::account-id ::posting-type ::amount]))

(s/def ::entry-lines
  (s/coll-of ::entry-line :kind vector?))

(s/def ::entry
  (s/keys :req-un [::entry-lines]))

;; Domain Rules
;; (One rule one reject reason.)

(defn- at-least-two-lines? [entry-lines]
  (<= 2 (count entry-lines)) )

(defn- distinct-line-ids? [entry-lines]
  (= (count entry-lines) (count (set (map :line-id entry-lines)))))

(defn- known-accounts? [accounts entry-lines]
  (every? #(contains? accounts (:account-id %) entry-lines)))

(defn- sum-amount [entry-lines]
  (apply + (map :amount entry-lines)))

(defn- balanced-lines? [entry-lines]
  (boolean
   (let [{:keys [debit credit]} (group-by :posting-type entry-lines)]
     (and (seq debit)
          (seq credit)
          (= (sum-amount debit)
             (sum-amount credit))))))

;; Boundary (to external Accounting Systems)

(defn- existed-accounts? [accounts entry]
  {:pre [(s/valid? ::accounts accounts)
         (s/valid? ::entry entry)]}
  (boolean
   (every? #(contains? accounts (:account-id %))
           (:entry-lines entry))))


;; == domain level ==

(defn accept-entry [accounts raw-entry]
  (let [entry-lines (:entry-lines raw-entry)]
    (cond
      (not (s/valid? ::entry-lines entry-lines))
      {:accepted? false :reasons [:invalid-shape]}

      (not (at-least-two-lines? entry-lines))
      {:accepted? false :reasons [:too-few-lines]}

      (not (distinct-line-ids? entry-lines))
      {:accepted? false :reasons [:duplicate-line-id]}

      (not (known-accounts? accounts entry-lines))
      {:accepted? false :reasons [:unknown-account]}

      (not (balanced-lines? entry-lines))
      {:accepted? false :reasons [:unbalanced]}

      :else
      {:accepted? true :entry raw-entry})))

(defn valid-entry? [accounts raw-entry]
  (:accepted? (accept-entry accounts raw-entry)))


;; Operations on accepted entries
(defn account-net [entries account-id]
   (reduce (fn [total line]
            (if (= account-id (:account-id line))
              (+ total (if (= :debit (:posting-type line))
                         (:amount line)
                         (- (:amount line))))
              total))
          0
          (mapcat :entry-lines entries)))

#_(defn make-account [{:keys [account-id classification] :as account}]
  {:pre [(s/valid? ::account account)]}
  account)
