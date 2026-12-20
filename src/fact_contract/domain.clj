(ns fact-contract.domain
  (:require
   [clojure.spec.alpha :as s]))

(s/def ::account-id (s/and string? not-empty))

(s/def ::classification #{:asset :liability :equity :revenue :expense})

(s/def ::account (s/keys :req-un [::account-id ::classification]))

(s/def ::accounts (s/keys :req-un [::account-id ::account]))

(s/def ::posting-type #{:debit :credit})

(s/def ::amount (s/and number? pos?))

(s/def ::entry-line (s/keys :req-un [::account-id ::posting-type ::amount]))

(s/def ::entry-lines (s/and (s/coll-of ::entry-line :kind vector?)
                                    #(<= 2 (count %))))

(s/def ::entry (s/keys :req-un [::entry-lines]))

;; == implementation level ==

;; (def all-accounts [])

(defn- grouping-by-posting-type [entry]
  {:pre [(s/valid? ::entry entry)]}
  (let [{:keys [entry-lines]} entry]
    (group-by :posting-type entry-lines)))

(defn- amount [entry-lines]
  {:pre [(s/valid? ::entry-lines entry-lines)]}
  (apply + (map :amount entry-lines)))

(defn- existed-accounts? [accounts entry]
  {:pre [(s/valid? ::entry entry)]}
  (boolean
   (every? #(contains? accounts (:account-id %))
           (:entry-lines entry))))

(defn- balanced-entry? [entry]
  {:pre [(s/valid? ::entry entry)]}
  (boolean
   (let [{:keys [debit credit]} (grouping-by-posting-type entry)]
     (and debit credit (= (amount debit) (amount credit))))))

;; == domain level ==
(defn make-account [{:keys [account-id classification] :as account}]
  {:pre [(s/valid? ::account account)]}
  account)

(defn get-entry-lines [entry]
  (:entry-lines entry))

(defn valid-entry? [accounts entry]
  {:pre [(s/valid? ::entry entry)]}
  (and (existed-accounts? accounts entry)
       (balanced-entry? entry)))

(defn amount-net [entries account-id]
   (reduce (fn [total line]
            (if (= acct-id (:account-id line))
              (+ total (if (= :debit (:posting-type line))
                         (:amount line)
                         (- (:amount line))))
              total))
          0
          (mapcat :journal-entry-lines entries))

