(ns fact-contract.qbo.inference
  "Infer QBO ledger-account-keys from the BalanceSheet report tree.

  QBO BalanceSheet leaf rows carry account ids and sit under nested section
  labels. This namespace implements a rule-based inference claim, not an
  authoritative account-to-FSLI mapping: matching is by normalized label
  against section path or leaf account name, with no hard-coded synonyms."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.string :as string]
   [fact-contract.domain :as domain]
   [fact-contract.qbo.adapter :as adapter]))

;; ==========
;; Raw BalanceSheet report traversal

(defn- data-row? [node]
  (and (= "Data" (:type node))
       (seq (:ColData node))))

(defn- walk-balance-sheet [node path out]
  (cond
    (data-row? node)
    (let [cells (vec (:ColData node))
          account-cell (nth cells 0 nil)
          account-id (some-> account-cell :id str)
          account-name (:value account-cell)
          reported-value (:value (nth cells 1 nil))]
      (when (and (not (adapter/blank-value? account-id))
                 (not (adapter/blank-value? account-name)))
        (swap! out conj
               {:account-id account-id
                :account-name account-name
                :path path
                :value (adapter/parse-money reported-value)})))

    (or (:Header node) (:Summary node))
    (let [header-label (:value (get-in node [:Header :ColData 0]))
          next-path (if (adapter/blank-value? header-label)
                      path
                      (conj path header-label))]
      (doseq [child (get-in node [:Rows :Row])]
        (walk-balance-sheet child next-path out)))

    :else nil))

(defn balance-sheet-account-rows
  "Walk a raw QBO BalanceSheet report tree and return account-backed leaf
  rows with their ancestor section path:
  {:account-id ... :account-name ... :path [...] :value ...}.

  Computed rows without an account id (Retained Earnings, Net Income) are
  not accounts and are skipped."
  [raw-balance-sheet]
  (let [out (atom [])]
    (doseq [section (get-in raw-balance-sheet [:Rows :Row])]
      (walk-balance-sheet section [] out))
    @out))

;; ==========
;; Label matching and inference claim

(defn- normalize-label [s]
  (when (string? s)
    (-> s
        string/trim
        string/lower-case
        (string/replace #"\s+" " "))))

(defn- row-matches-label? [target row]
  (or (= target (normalize-label (:account-name row)))
      (boolean (some #(= target (normalize-label %)) (:path row)))))

(defn- candidate-labels [rows]
  (->> rows
       (mapcat (fn [{:keys [account-name path]}]
                 (cons account-name path)))
       distinct
       sort
       vec))

(defn infer-balance-sheet-ledger-account-keys
  "Infer ledger-account-keys for a balance-sheet statement figure from a raw
  QBO BalanceSheet report tree.

  Matching is a normalized (trim/lower-case/collapse-whitespace) exact match
  against either a section path label or a leaf account name. It does not
  apply synonyms such as Trade receivables -> Accounts Receivable; those are
  management mapping or a future explicit alias rule.

  Returns either:
    {:status :inferred
     :ledger-account-keys #{ledger-account-key ...}
     :matched-paths [[section label ...] ...]
     :claim claim-metadata}

  or:
    {:status :unknown
     :reason :no-matching-qbo-section
     :fsli fslis
     :candidate-labels [...]}

  The claim always records owner :fact-contract-system, provenance
  :qbo-inference and a versioned rule identifier."
  [raw-balance-sheet statement-figure]
  (when-not (s/valid? ::domain/statement-figure statement-figure)
    (throw (ex-info "Invalid statement-figure for QBO inference"
                    {:type :invalid-statement-figure})))
  (let [rows (balance-sheet-account-rows raw-balance-sheet)
        target (normalize-label (:fsli statement-figure))
        matches (filterv #(row-matches-label? target %) rows)]
    (if (empty? matches)
      {:status :unknown
       :reason :no-matching-qbo-section
       :fsli (:fsli statement-figure)
       :candidate-labels (candidate-labels rows)}
      {:status :inferred
       :ledger-account-keys
       (into #{}
             (map (fn [{:keys [account-id]}]
                    [(:accounting-system statement-figure)
                     (:accounting-tenant statement-figure)
                     account-id]))
             matches)
       :matched-paths (vec (distinct (map :path matches)))
       :claim {:claim-owner :fact-contract-system
               :claim-scope (domain/statement-figure-key statement-figure)
               :claim-provenance :qbo-inference
               :claim-version "balance-sheet-label-match-v1"}})))
