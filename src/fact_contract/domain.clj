(ns fact-contract.domain
  (:require
   [clojure.spec.alpha :as s]))

;; ==========
;; Attributes

;;;; Account is source system’s vacabulary and detail.
(s/def ::account-id (s/and string? not-empty))
(s/def ::account-name (s/and string? not-empty))
(s/def ::account-number (s/and string? not-empty))
(s/def ::account-type (s/and string? not-empty)) ; raw QBO AccountType like "Income" "Cash"
(s/def ::line-id (s/and string? not-empty))
(s/def ::posting-type #{:debit :credit})
(s/def ::amount (s/and decimal? pos?))
(s/def ::source-system #{:quickbooks})
(s/def ::source-tenant (s/and string? not-empty))
(s/def ::source-record-type
  #{:invoice
    :payment
    :bill
    :bill-payment
    :credit-memo
    :deposit
    :inventory-adjustment
    :journal-entry
    :purchase
    :refund-receipt
    :sales-receipt})
(s/def ::source-record-id (s/and string? not-empty))
(s/def ::txn-date (s/and string? not-empty))

;;;; Classification is our model's vacabulary. To coarse accounting class.
;; (s/def ::classification #{:asset :liability :equity :revenue :expense})

;; ===========
;; Data Shapes
;; (Passing shape validation does not guarantee acceptance.)

(s/def ::source
  (s/keys :req-un [::source-system
                   ::source-tenant
                   ::source-record-type
                   ::source-record-id]))

(s/def ::account
  (s/keys :req-un [::account-id ::account-name ::account-type]
          :opt-un [::account-number]))

(defn- consistent-account-ids [accounts]
  (every? (fn [[id account]] (= id (:account-id account))) accounts))

(s/def ::accounts
  (s/and (s/map-of ::account-id ::account)
         consistent-account-ids))
;; {"4010" {:account-id "4010"
;;          :account-name "Product sales - EU"
;;          :account-type "Income"}
;;  "1000" {:account-id "1000"
;;          :account-name "Cash"
;;          :account-type "Bank"}}

(s/def ::entry-line
  (s/keys :req-un [::line-id ::account-id ::posting-type ::amount]))

(s/def ::entry-lines
  (s/coll-of ::entry-line :kind vector?))

(s/def ::entry
  (s/keys :req-un [::source ::txn-date ::entry-lines]))

;; Domain Rules
;; (One rule one reject reason.)

(defn- at-least-two-lines? [entry-lines]
  (<= 2 (count entry-lines)))

(defn- distinct-line-ids? [entry-lines]
  (= (count entry-lines) (count (set (map :line-id entry-lines)))))

(defn- known-accounts? [accounts entry-lines]
  (every? #(contains? accounts (:account-id %)) entry-lines))

(defn- sum-amount [entry-lines]
  (reduce + 0M (map :amount entry-lines)))

(defn- balanced-lines? [entry-lines]
  (boolean
   (let [{:keys [debit credit]} (group-by :posting-type entry-lines)]
     (and (seq debit)
          (seq credit)
          (= (sum-amount debit)
             (sum-amount credit))))))

;; Boundary (to external Accounting Systems)

;; Just considering importing rejection。It's not about reviewer's exception、evidence gap analysis.
;; {:source {:source-system :quickbooks
;;           :source-tenant "sandbox"
;;           :source-record-type :journal-entry
;;           :source-record-id "16536"}
;;  :txn-date "2025-03-22"
;;  :entry-lines [{:line-id "1"
;;                 :account-id "4010"
;;                 :posting-type :debit
;;                 :amount 240096.36}
;;                {:line-id "2"
;;                 :account-id "1200"
;;                 :posting-type :credit
;;                 :amount 240096.36}]}
(defn accept-entry
  [raw-entry]
  (let [entry-lines (:entry-lines raw-entry)]
    (cond
      (not (s/valid? ::entry raw-entry))
      {:accepted? false :reasons [:invalid-shape]}

      (not (at-least-two-lines? entry-lines))
      {:accepted? false :reasons [:too-few-lines]}

      (not (distinct-line-ids? entry-lines))
      {:accepted? false :reasons [:duplicate-line-id]}

      (not (balanced-lines? entry-lines))
      {:accepted? false :reasons [:unbalanced]}

      :else
      {:accepted? true :entry raw-entry})))

(defn acceptable-entry? [raw-entry]
  (:accepted? (accept-entry raw-entry)))

;; Operations on accepted entries
(defn account-net
  "account-net only valid for entries that passed accept-entry."
  [entries account-id]
  {:pre [(every? acceptable-entry? entries)]}
  (reduce (fn [total line]
            (if (= account-id (:account-id line))
              (+ total (if (= :debit (:posting-type line))
                         (:amount line)
                         (- (:amount line))))
              total))
          0M
          (mapcat :entry-lines entries)))

#_(defn make-account [{:keys [account-id classification] :as account}]
    {:pre [(s/valid? ::account account)]}
    account)
