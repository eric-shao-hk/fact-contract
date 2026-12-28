(ns fact-contract.domain
  (:require
   [clojure.spec.alpha :as s]))

;; ==========
;; Attributes

;;;; Account is accounting system’s vocabulary and detail.
(s/def ::account-id (s/and string? not-empty))
(s/def ::account-name (s/and string? not-empty))
(s/def ::account-number (s/and string? not-empty))
(s/def ::account-type (s/and string? not-empty)) ; raw accounting-system account type (e.g. QBO AccountType)
(s/def ::line-id (s/and string? not-empty))
(s/def ::posting-type #{:debit :credit})
(s/def ::amount (s/and decimal? pos?))
(s/def ::accounting-system keyword?)
(s/def ::accounting-tenant (s/and string? not-empty))
(s/def ::accounting-record-type keyword?)
(s/def ::accounting-record-id (s/and string? not-empty))
(s/def ::txn-date (s/and string? not-empty))

;;;; Classification / FSLI vocabulary
(s/def ::classification #{:asset :liability :equity :revenue :expense})
(s/def ::fsli (s/and string? not-empty))
(s/def ::normal-balance #{:debit :credit})
(s/def ::presentation-sign #{:positive :negative})
(s/def ::reviewed-by (s/and string? not-empty))
(s/def ::rule-version (s/and string? not-empty))

;;;; Claim vocabulary
(s/def ::claim-owner #{:management :fact-contract-system :advisor})
(s/def ::claim-provenance keyword?)
(s/def ::claim-version (s/and string? not-empty))

;;;; Statement figure vocabulary (first slice: closing balance only)
(defn- iso-date? [s]
  (boolean
   (and (string? s)
        (try
          (java.time.LocalDate/parse s)
          true
          (catch java.time.format.DateTimeParseException _
            false)))))

(s/def ::statement-type #{:balance-sheet})
(s/def ::as-of iso-date?)
(s/def ::value decimal?)

;; ===========
;; Data Shapes
;; (Passing shape validation does not guarantee acceptance.)

(s/def ::accounting-record-ref
  (s/keys :req-un [::accounting-system
                   ::accounting-tenant
                   ::accounting-record-type
                   ::accounting-record-id]))

(s/def ::account
  (s/keys :req-un [::account-id ::account-name ::account-type]
          :opt-un [::account-number]))

(s/def ::ledger-account-key
  (s/tuple ::accounting-system ::accounting-tenant ::account-id))

(defn- consistent-account-keys? [accounts]
  (every? (fn [[[_ _ account-id] account]]
            (= account-id (:account-id account)))
          accounts))

(s/def ::accounts
  (s/and (s/map-of ::ledger-account-key ::account)
         consistent-account-keys?))

(defn- consistent-fsli-keys? [fslis]
  (every? (fn [[fsli definition]]
            (= fsli (:fsli definition)))
          fslis))

(s/def ::fsli-definition
  (s/keys :req-un [::fsli
                   ::classification
                   ::normal-balance
                   ::presentation-sign]))

(s/def ::fsli-definitions
  (s/and (s/map-of ::fsli ::fsli-definition)
         consistent-fsli-keys?))

;; A reported figure in the seller's financial statement.
;; First slice supports balance-sheet closing balances; P&L period is later.
(s/def ::statement-figure
  (s/keys :req-un [::accounting-system
                   ::accounting-tenant
                   ::statement-type
                   ::fsli
                   ::as-of
                   ::value]))

(s/def ::statement-figure-key
  (s/tuple ::accounting-system
           ::accounting-tenant
           ::statement-type
           ::fsli
           ::as-of))

(defn statement-figure-key
  "Identity of a statement figure, excluding its reported value."
  [figure]
  (mapv figure [:accounting-system :accounting-tenant :statement-type :fsli :as-of]))

;; Claim metadata records who made a claim, in which scope, from which
;; source/version. The asserted content itself stays in the subject value.
(s/def ::claim-scope ::statement-figure-key)
(s/def ::claim-metadata
  (s/keys :req-un [::claim-owner
                   ::claim-scope
                   ::claim-provenance
                   ::claim-version]))

(s/def ::claim-subject
  #{:statement-figure
    :expected-account-population
    :reported-account-balances
    :opening-account-balances
    :ledger-account-keys})

(s/def ::claims
  (s/map-of ::claim-subject ::claim-metadata))

;; Advisor review of a statement figure and its evidence version.
(s/def ::review-conclusion
  #{:no-exception :exception :open-item})
(s/def ::reviewed-evidence-version (s/and string? not-empty))

(s/def ::statement-figure-review
  (s/keys :req-un [::statement-figure-key
                   ::reviewed-by
                   ::review-conclusion
                   ::reviewed-evidence-version]))

(s/def ::entry-line
  (s/keys :req-un [::line-id ::account-id ::posting-type ::amount]))

(s/def ::entry-lines
  (s/coll-of ::entry-line :kind vector?))

(s/def ::entry
  (s/keys :req-un [::accounting-record-ref ::txn-date ::entry-lines]))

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
;; {:accounting-record-ref {:accounting-system :quickbooks
;;           :accounting-tenant "sandbox"
;;           :accounting-record-type :manual-journal-entry
;;           :accounting-record-id "16536"}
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
