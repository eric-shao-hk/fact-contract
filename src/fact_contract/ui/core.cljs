(ns fact-contract.ui.core
  "Fulcro application served at /fulcro.

  Reads and writes go through Fulcro's Transit EQL remote at /api/eql. Entity
  components declare query + ident so findings, claims, claim reviews, and
  finding-review events are normalized in the client database. The classic
  fixture page at / remains the vanilla fallback."
  (:require
   [com.fulcrologic.fulcro.application :as app]
   [com.fulcrologic.fulcro.components :as comp :refer [defsc]]
   [com.fulcrologic.fulcro.data-fetch :as df]
   [com.fulcrologic.fulcro.dom :as dom]
   [com.fulcrologic.fulcro.mutations :refer [defmutation]]
   [com.fulcrologic.fulcro.networking.http-remote :as fhr]
   [com.fulcrologic.fulcro.react.version18 :refer [with-react18]]))


(declare save-finding-review set-active-tab sync-active-tab set-selected-figure Dashboard load-dashboard!)

(defn- tab-from-hash
  []
  (case js/location.hash
    "#proof-of-cash" :proof-of-cash
    "#findings" :findings
    :statements))

(defonce app
  (-> (app/fulcro-app
       {:remotes {:remote (fhr/fulcro-http-remote {:url "/api/eql"})}
        :client-did-mount (fn [_]
                            (swap! (::app/state-atom app)
                                   assoc :ui/active-tab (tab-from-hash))
                            (when (exists? js/window)
                              (.addEventListener
                               js/window "hashchange"
                               (fn [_]
                                 (comp/transact!
                                  app
                                  [(sync-active-tab {:tab (tab-from-hash)})]))))
                            (load-dashboard!))
        :global-error-action
        (fn [{:keys [state result]}]
          (swap! state assoc :ui/error
                 (or (get-in result [:body :error])
                     (:error-text result)
                     "Request failed.")))})
      (with-react18)))

(defn- kw-str
  [value]
  (cond
    (keyword? value) (subs (str value) 1)
    (nil? value) ""
    :else (str value)))

(defn- status-class
  [status]
  (-> (kw-str (or status "open"))
      (.toLowerCase)))

(defn- chip
  [text]
  (dom/span {:className "chip"} (str text)))

(defn- evidence-chips
  [refs]
  (when (seq refs)
    (dom/div {:className "chips evidence"}
      (map-indexed (fn [i ev]
                     (dom/span {:className "chip" :key i}
                       (str (:evidence/source-tier ev) " · "
                            (:evidence/record-type ev) ":"
                            (:evidence/record-id ev))))
                   refs))))

(defn- short-hash
  [hash]
  (when (string? hash)
    (if (> (count hash) 16)
      (str (subs hash 0 16) "…")
      hash)))

;; ---------------------------------------------------------------------------
;; Normalized entity components (query + ident => Fulcro client graph tables)
;; ---------------------------------------------------------------------------

(defsc FindingReview
  [this {:finding-review/keys [id reviewer management-response
                              response-evidence-refs conclusion
                              reviewed-evidence-hashes reviewed-at
                              status finding-status]}]
  {:query [:finding-review/id :finding-review/finding-id
           :finding-review/reviewer :finding-review/management-response
           :finding-review/response-evidence-refs
           :finding-review/conclusion
           :finding-review/reviewed-evidence-hashes
           :finding-review/reviewed-at
           :finding-review/status :finding-review/finding-status]
   :ident :finding-review/id
   :initial-state {}}
  (dom/div {:className "review-history-item"}
    (dom/div {:className "line"}
      (dom/strong {} (str reviewer))
      (dom/span {:className (str "status " (status-class status))}
        (kw-str status)))
    (dom/div {:className "meta"}
      (str (kw-str conclusion) " · " reviewed-at " · " id))
    (when (seq management-response)
      (dom/div {:className "response"}
        (dom/strong {} "Management response: ")
        (str management-response)))
    (when (seq response-evidence-refs)
      (dom/div {:className "chips evidence"}
        (map-indexed
         (fn [i ref]
           (dom/span {:className "chip" :key i}
             (str (:evidence/source-tier ref) " · "
                  (:evidence/record-type ref) ":"
                  (:evidence/record-id ref))))
         response-evidence-refs)))
    (when (seq reviewed-evidence-hashes)
      (dom/div {:className "meta"}
        (str "Bound to " (count reviewed-evidence-hashes)
             " reviewed evidence hash(es)")))
    (when finding-status
      (dom/div {:className "meta"}
        (str "Implied finding status: " (kw-str finding-status))))))

(def ui-finding-review
  (comp/factory FindingReview {:keyfn :finding-review/id}))

(defsc Finding
  [this props]
  {:query [:finding/id :finding/type :finding/message :finding/question
           :finding/status :finding/rule :finding/evidence-refs
           :ui/saving?
           {:finding/reviews (comp/get-query FindingReview)}]
   :ident :finding/id
   :initial-state {:finding/reviews [] :ui/saving? false}}
  (let [{:finding/keys [id type message question status rule
                        evidence-refs reviews]} props
        saving? (:ui/saving? props)]
    (dom/article {:className "finding"
                  :data-status (status-class status)}
      (dom/div {:className "finding-head"}
        (dom/span {:className "type"} (kw-str type))
        (dom/span {:className (str "status " (status-class status))}
          (kw-str (or status "open"))))
      (dom/h3 {} (str message))
      (dom/p {:className "question"}
        (dom/strong {} "Question for management: ")
        (str question))
      (dom/div {:className "meta"}
        (str "Rule: " (kw-str (:rule/id rule)) " / "
             (kw-str (:rule/version rule))
             " · ID: " id))
      (evidence-chips evidence-refs)
      (dom/form {:className "review-form"
                 :onSubmit (fn [event]
                             (.preventDefault event)
                             (let [form (.-currentTarget event)
                                   data (js/FormData. form)]
                               (comp/transact!
                                this
                                [(save-finding-review
                                  {:finding-id id
                                   :conclusion (.get data "conclusion")
                                   :reviewer (or (.get data "reviewer")
                                                 "demo-advisor")
                                   :management-response
                                   (or (.get data "management-response") "")})])))}
        (dom/select {:name "conclusion"
                     :defaultValue "open-item"
                     :aria-label "Conclusion"}
          (dom/option {:value "open-item"} "open-item")
          (dom/option {:value "exception"} "exception")
          (dom/option {:value "no-exception"} "no-exception"))
        (dom/input {:name "reviewer"
                    :defaultValue "demo-advisor"
                    :aria-label "Reviewer"})
        (dom/input {:name "management-response"
                    :placeholder "Management response (optional for open-item)"
                    :aria-label "Management response"})
        (dom/button {:type "submit" :disabled saving?}
          (if saving? "Saving…" "Save review")))
      (when (seq reviews)
        (dom/div {:className "review-history"}
          (dom/div {:className "meta"}
            (str "Review history (" (count reviews) ")"))
          (mapv ui-finding-review reviews))))))

(def ui-finding
  (comp/factory Finding {:keyfn :finding/id}))

(defsc Claim
  [this {:claim/keys [id label value assertion owner evidence]}]
  {:query [:claim/id :claim/label :claim/value :claim/assertion
           :claim/owner :claim/evidence]
   :ident :claim/id
   :initial-state {}}
  (dom/article {:className "claim"}
    (dom/h3 {}
      (str label " ")
      (dom/span {:className "value"} (str "= " value)))
    (dom/div {:className "meta"}
      (str id " · " (kw-str assertion) " · " (kw-str owner)))
    (evidence-chips evidence)))

(def ui-claim
  (comp/factory Claim {:keyfn :claim/id}))

(defsc ClaimReview
  [this {:review/keys [id target-claim-id target-claim-version
                       reviewer conclusion reviewed-at status]}]
  {:query [:review/id :review/target-claim-id :review/target-claim-version
           :review/reviewer :review/conclusion :review/reviewed-at
           :review/status]
   :ident :review/id
   :initial-state {}}
  (dom/article {:className "review"}
    (dom/div {:className "line"}
      (dom/strong {} (str id))
      (dom/span {:className (str "status " (status-class status))}
        (kw-str status)))
    (dom/div {:className "meta"}
      (str target-claim-id " @ " target-claim-version
           " · " (kw-str conclusion)))
    (dom/div {:className "meta"}
      (str "Reviewer: " reviewer " · " reviewed-at))))

(def ui-claim-review
  (comp/factory ClaimReview {:keyfn :review/id}))

(defsc Revision
  [this {:databook/keys [revision-id stored-at content-hash title mode counts]}]
  {:query [:databook/revision-id :databook/stored-at
           :databook/content-hash :databook/title
           :databook/mode :databook/counts]
   :ident :databook/revision-id
   :initial-state {}}
  (dom/div {:className "review-history-item"}
    (dom/div {:className "line"}
      (dom/strong {} (str title))
      (dom/span {:className "status passed"} (kw-str mode)))
    (dom/div {:className "meta"}
      (str "Stored " stored-at " · hash " (short-hash content-hash)))
    (dom/div {:className "meta"}
      (str "Findings: " (or (:findings counts) 0)
           " · Claims: " (or (:claims counts) 0)))))

(def ui-revision
  (comp/factory Revision {:keyfn :databook/revision-id}))

(defsc StoreInfo
  [this {:store/keys [backend] :databook/keys [id revision-count]}]
  {:query [:store/backend :databook/id :databook/revision-count]
   :initial-state {:store/backend nil
                   :databook/id nil
                   :databook/revision-count 0}}
  (dom/div {:className "meta"}
    (str "Databook: " (or id "—")
         " · revisions: " (or revision-count 0)
         " · backend: " (kw-str (or backend "unknown")))))

(def ui-store-info (comp/factory StoreInfo))

(defsc StoreHistory
  [this {:databook/keys [revision-count revisions]}]
  {:query [:databook/revision-count
           {:databook/revisions (comp/get-query Revision)}]
   :initial-state {:databook/revision-count 0
                   :databook/revisions []}}
  (if (seq revisions)
    (dom/div {} (mapv ui-revision revisions))
    (dom/p {:className "muted"}
      "In-memory store: finding reviews and databook revisions reset on restart.")))

(def ui-store-history (comp/factory StoreHistory))

;; ---------------------------------------------------------------------------
;; Render helpers
;; ---------------------------------------------------------------------------

(defn- scope-summary
  [scope]
  (let [statement (:scope/statement scope)
        entity (:scope/entity scope)
        currency (:scope/currency scope)]
    (str (or entity "—")
         " · " (kw-str statement)
         " · " (or (when (:scope/from scope)
                     (str (:scope/from scope) " → " (:scope/to scope)))
                   (:scope/as-of scope)
                   "—")
         " · " (kw-str currency))))

(defn- format-amount
  [value]
  (let [n (js/Number. (str value))]
    (if (js/isNaN n)
      (str value)
      (.toLocaleString n "en-US"
                       #js {:minimumFractionDigits 0
                            :maximumFractionDigits 2}))))

(defn- drill-leaves
  [node]
  (let [children (:drill/children node)]
    (if (seq children)
      (mapcat drill-leaves children)
      [node])))

(defn- render-proof-of-cash
  [poc]
  (if-not (:proof-of-cash/id poc)
    (dom/p {:className "muted"}
      (str (or (:proof-of-cash/reason poc) "Not available")))
    (let [adjustments (:proof-of-cash/adjustments poc)
          items (cond-> [["Overall" (kw-str (:proof-of-cash/outcome poc))]
                         ["Book side" (kw-str (:proof-of-cash/book-outcome poc))]
                         ["Bank side" (kw-str (:proof-of-cash/bank-outcome poc))]
                         ["Bridge" (kw-str (:proof-of-cash/bridge-outcome poc))]]
                  (:proof-of-cash/book-closing poc)
                  (conj ["Book closing" (format-amount (:proof-of-cash/book-closing poc))])

                  (:proof-of-cash/bank-closing poc)
                  (conj ["Bank closing" (format-amount (:proof-of-cash/bank-closing poc))]))]
      (dom/div {}
        (dom/div {:className "poc-grid"}
          (mapv (fn [[label value]]
                  (dom/div {:className "poc-card" :key label}
                    (dom/div {:className "label"} label)
                    (dom/div {:className "value"} (kw-str value))))
                items))
        (dom/div {:className "chips" :style {:marginTop ".8rem"}}
          (if (seq adjustments)
            (mapv (fn [item]
                    (dom/span {:className "chip"
                               :key (str (:reconciling-item/type item)
                                         (:reconciling-item/effect item))}
                      (str (:reconciling-item/type item) " "
                           (:reconciling-item/effect item) " "
                           (:reconciling-item/value item))))
                  adjustments)
            (chip "no adjustments")))))))

;; ---------------------------------------------------------------------------
;; Statement review + evidence trail (Fact Contract figures only)
;; ---------------------------------------------------------------------------

(def ^:private guided-figures
  ["demo-revenue-refused" "demo-cash-stated"])

(defn- find-figure-context
  [databook figure-id]
  (let [figure (first (filter #(= figure-id (:figure/id %))
                              (or (:databook/figures databook) [])))
        tree (first (filter #(= figure-id (:drill/figure-id %))
                            (or (:databook/drill-trees databook) [])))]
    (when figure
      {:figure figure :tree tree})))

(defn- figure-period-label
  [figure]
  (let [scope (:figure/scope figure)]
    (if (:scope/as-of scope)
      (str "As of " (:scope/as-of scope))
      (str (:scope/from scope) " → " (:scope/to scope)))))

(defn- render-statement-table
  [this kind title meta figures tree-by-figure selected-figure]
  (let [grid-cols "minmax(190px, 1.8fr) minmax(168px, 1.2fr) 92px 112px"]
    (dom/section {:className "statement" :key kind}
      (dom/header {:className "statement-head"}
        (dom/div {:className "statement-title-block"}
          (dom/span {:className "statement-index"}
            (if (= kind "pl") "01" "02"))
          (dom/div {}
            (dom/div {:className "statement-kicker"}
              (if (= kind "pl") "P&L" "Balance sheet"))
            (dom/h2 {} title)))
        (dom/span {:className "statement-meta"} meta))
      (dom/div {:className "statement-scroll"}
        (dom/div {:className "statement-table" :role "table"
                  :aria-label (str title " — synthetic fixture")}
          (dom/div {:className "statement-row statement-head-row"
                    :role "row"
                    :style {:gridTemplateColumns grid-cols}}
            (dom/span {:className "statement-row-label"
                       :role "columnheader"} "Figure")
            (dom/span {:className "statement-col-label left"
                       :role "columnheader"}
              (if (= kind "pl") "Period" "As of"))
            (dom/span {:className "statement-col-label right"
                       :role "columnheader"} "Status")
            (dom/span {:className "statement-col-label right"
                       :role "columnheader"} "Amount"))
          (if (seq figures)
            (mapv (fn [figure]
                    (let [figure-id (:figure/id figure)
                          selected? (= figure-id selected-figure)
                          refused? (= :refused (:figure/status figure))]
                      (dom/div {:className (str "statement-row"
                                              (when selected? " selected-row"))
                                :role "row"
                                :key figure-id
                                :style {:gridTemplateColumns grid-cols}}
                        (dom/span {:className "statement-row-label"
                                   :role "rowheader"}
                          (str (:figure/label figure)))
                        (dom/span {:className "statement-cell period"}
                          (figure-period-label figure))
                        (dom/span {:className "statement-cell status-cell"}
                          (dom/span {:className (str "status "
                                                     (if refused?
                                                       "refused"
                                                       "passed"))}
                            (kw-str (:figure/status figure))))
                        (dom/span {:className "statement-cell amount-cell"}
                          (dom/button
                           {:type "button"
                            :className (str "statement-val"
                                            (when refused? " refused")
                                            (when selected? " selected"))
                            :aria-pressed (str selected?)
                            :title "Open evidence trail"
                            :onClick (fn [_]
                                       (comp/transact!
                                        this
                                        [(set-selected-figure
                                          {:figure-id figure-id})]))}
                           (if refused?
                             "withheld"
                             (format-amount (:figure/amount figure)))))))
                    )
                  figures)
            (dom/div {:className "statement-empty muted"}
              "No statement figures in this fixture.")))))))

(defn- render-evidence-trail
  [databook selected-figure]
  (if-let [{:keys [figure tree]} (find-figure-context databook selected-figure)]
    (let [tree-root (:drill/root tree)
          refused? (= :refused (:figure/status figure))
          leaves (when tree-root (drill-leaves tree-root))]
      (dom/aside {:className "trail" :aria-live "polite"}
        (dom/div {:className "trail-top"}
          (dom/div {:className "trail-kicker"} "Evidence trail")
          (dom/span {:className (str "trail-stamp "
                                     (if refused? "withheld" "stated"))}
            (if refused? "Withheld" "Stated")))
        (dom/div {:className "trail-title"}
          (str (:figure/label figure)))
        (dom/div {:className "trail-sub"}
          (scope-summary (:figure/scope figure)))
        (if refused?
          (dom/div {:className "trail-withheld"}
            (dom/div {:className "trail-withheld-label"} "Amount withheld")
            (dom/p {:className "trail-message"} (:figure/message figure))
            (dom/div {:className "trail-missing"}
              (mapv (fn [entry-id]
                      (dom/span {:className "missing-chip" :key entry-id}
                        (str "missing · " entry-id)))
                    (:figure/missing-entry-ids figure))))
          (dom/div {:className "trail-version"}
            (str (:figure/entries figure) " evidenced entries · "
                 (count (:figure/evidence-version figure)) " evidence hash(es))")
            (dom/div {:className "trail-hashes"}
              (mapv (fn [hash]
                      (dom/span {:className "trail-hash" :key hash}
                        (short-hash hash)))
                    (:figure/evidence-version figure)))))
        (when (seq leaves)
          (dom/div {:className "trail-entries"}
            (mapv (fn [idx leaf]
                    (let [ref (first (:drill/evidence-refs leaf))
                          value (:drill/value leaf)]
                      (dom/div {:className (str "trail-entry"
                                                (when (nil? value) " missing"))
                                :key (:drill/claim-id leaf)}
                        (dom/span {:className "trail-entry-num"}
                          (str (inc idx)))
                        (dom/div {:className "trail-entry-main"}
                          (dom/div {:className "trail-entry-label"}
                            (str (:drill/label leaf)))
                          (dom/div {:className "trail-entry-source"}
                            (if ref
                              (str (kw-str (:evidence/source-tier ref))
                                   " · " (kw-str (:evidence/record-type ref))
                                   ":" (:evidence/record-id ref))
                              "no provenance")))
                        (dom/span {:className (str "trail-entry-amount"
                                                   (when (nil? value) " missing"))}
                          (if (some? value)
                            (format-amount value)
                            "no evidence")))))
                  (range)
                  leaves)))
        (when (and (= :balance-sheet
                      (get-in figure [:figure/scope :scope/statement]))
                   (seq (get-in databook [:databook/proof-of-cash
                                          :proof-of-cash/bank-accounts])))
          (let [poc (:databook/proof-of-cash databook)
                adjustments (:proof-of-cash/adjustments poc)]
            (dom/div {:className "trail-bank"}
              (dom/div {:className "trail-bank-head"}
                (dom/span {:className "trail-bank-kicker"}
                  "Bank side · Plaid · external")
                (dom/span {:className (str "status "
                                           (status-class
                                            (:proof-of-cash/bridge-outcome poc)))}
                  (str "bridge "
                       (kw-str (:proof-of-cash/bridge-outcome poc)))))
              (dom/div {:className "trail-bank-accounts"}
                (mapv (fn [acct]
                        (let [ref (:bank-account/evidence-ref acct)]
                          (dom/div {:className "trail-bank-row"
                                    :key (:bank-account/id acct)}
                            (dom/div {:className "trail-entry-main"}
                              (dom/div {:className "trail-entry-label"}
                                (str (:bank-account/name acct)))
                              (dom/div {:className "trail-entry-source"}
                                (str (kw-str (:evidence/source-tier ref))
                                     " · " (kw-str (:evidence/record-type ref))
                                     ":" (:evidence/record-id ref))))
                            (dom/span {:className "trail-entry-amount"}
                              (format-amount (:bank-account/current acct))))))
                      (:proof-of-cash/bank-accounts poc)))
              (when-let [adj (first adjustments)]
                (dom/div {:className "trail-bridge"}
                  (str "Book " (format-amount (:proof-of-cash/book-closing poc))
                       " + " (kw-str (:reconciling-item/type adj)) " "
                       (format-amount (:reconciling-item/value adj))
                       " = Bank "
                       (format-amount (:proof-of-cash/bank-closing poc)))))
              (dom/div {:className "trail-bank-note"}
                "Bank balances are external evidence, kept separate from ledger postings."))))
        (when-let [warnings (seq (filter
                                   #(= (:figure/id figure)
                                       (:cutoff-warning/figure-id %))
                                   (:databook/cutoff-warnings databook)))]
          (dom/div {:className "trail-cutoff"}
            (dom/div {:className "trail-cutoff-head"}
              (dom/span {:className "trail-cutoff-kicker"}
                "Cut-off warning")
              (dom/span {:className "status unknown"} "missing support"))
            (mapv (fn [warning]
                    (dom/div {:className "trail-cutoff-body"
                              :key (:cutoff-warning/id warning)}
                      (dom/div {:className "trail-cutoff-entry"}
                        (str "Entry · " (:cutoff-warning/entry-id warning)
                             " · " (kw-str (:cutoff-warning/assertion warning))))
                      (dom/div {:className "trail-cutoff-message"}
                        (:cutoff-warning/message warning))
                      (dom/div {:className "trail-cutoff-question"}
                        (:cutoff-warning/question warning))))
                  warnings)))
        (dom/div {:className "trail-foot"}
          (if refused?
            (str "Missing provenance blocks the figure · " (:figure/id figure))
            (str "Figure · " (:figure/id figure))))))
    (dom/aside {:className "trail trail-empty"}
      (dom/div {:className "trail-kicker"} "Evidence trail")
      (dom/p {:className "muted"}
        "Click a figure value — try Cash 2,000 or Revenue withheld — to open its evidence trail."))))

(defn- figures-for-statement
  [databook statement]
  (filter #(= statement (get-in % [:figure/scope :scope/statement]))
          (or (:databook/figures databook) [])))

(defn- statements-view
  [this databook selected-figure]
  (let [pl-figures (figures-for-statement databook :income-statement)
        bs-figures (figures-for-statement databook :balance-sheet)]
    (dom/div {:className "workspace-wrap"}
      (dom/div {:className "guided-strip"}
        (dom/div {:className "guided-text"}
          (dom/strong {} "Guided review")
          (dom/span {:className "guided-hint"}
            " Click a value to open its evidence trail, or try:")
          (dom/div {:className "guided-try"}
            (dom/button {:type "button"
                         :className "guided-try-btn"
                         :onClick (fn [_]
                                    (comp/transact!
                                     this
                                     [(set-selected-figure
                                       {:figure-id "demo-revenue-refused"})]))}
              "Revenue withheld → missing entry")
            (dom/button {:type "button"
                         :className "guided-try-btn"
                         :onClick (fn [_]
                                    (comp/transact!
                                     this
                                     [(set-selected-figure
                                       {:figure-id "demo-cash-stated"})]))}
              "Cash 2,000 → Plaid bank side")))
        (dom/div {:className "guided-dots" :aria-hidden "true"}
          (mapv (fn [figure-id]
                  (dom/span {:className (str "guided-dot"
                                            (when (= figure-id selected-figure)
                                              " active"))
                             :key figure-id}))
                guided-figures)))
      (dom/div {:className "workspace"}
        (dom/div {:className "statements"}
          (render-statement-table
           this "pl" "Income statement"
           "Period · USD · synthetic demo"
           pl-figures {} selected-figure)
          (render-statement-table
           this "bs" "Balance sheet"
           "As of · USD · synthetic demo"
           bs-figures {} selected-figure))
        (render-evidence-trail databook selected-figure)))))

(defn- proof-of-cash-view
  [databook]
  (let [{:databook/keys [proof-of-cash claims reviews]} databook]
    (dom/div {:className "tab-panel"}
      (dom/section {}
        (dom/h2 {} "Proof of cash "
          (dom/span {:className "muted"}
            "— book roll-forward, bank roll-forward, explicit bridge"))
        (dom/p {:className "section-lead"}
          "Two independent cash views must each close, then a named bridge must explain the difference. A failing bridge becomes a finding, never a hidden adjustment.")
        (dom/div {:className "steps"}
          (mapv (fn [[step title body]]
                  (dom/div {:className "step" :key step}
                    (dom/span {:className "step-num"} step)
                    (dom/div {}
                      (dom/strong {} title)
                      (dom/p {} body))))
                [["1" "Book roll-forward"
                  "Opening + deposits − withdrawals = closing, each line backed by evidence."]
                 ["2" "Bank roll-forward"
                  "The same identity from the independent bank evidence."]
                 ["3" "Bridge"
                  "Book closing + named reconciling items = bank closing."]]))
        (render-proof-of-cash (or proof-of-cash {})))
      (dom/section {}
        (dom/h2 {} "Supporting account claims")
        (if (seq claims)
          (dom/div {:className "two-col"} (mapv ui-claim claims))
          (dom/p {:className "muted"} "No claims.")))
      (dom/section {}
        (dom/h2 {} "Claim reviews "
          (dom/span {:className "muted"} "— current vs stale"))
        (if (seq reviews)
          (dom/div {:className "two-col"} (mapv ui-claim-review reviews))
          (dom/p {:className "muted"} "No claim reviews."))))))

(defn- findings-view
  [databook]
  (let [findings (:databook/findings databook)]
    (dom/div {:className "tab-panel"}
      (dom/section {}
        (dom/h2 {} "Forensic findings "
          (dom/span {:className "muted"}
            "— candidates and questions, not fraud conclusions"))
        (dom/p {:className "section-lead"}
          "The system surfaces a suspicious pattern with an evidence path and a question for management. The advisor makes the judgment.")
        (if (seq findings)
          (mapv ui-finding findings)
          (dom/p {:className "muted"} "No findings."))))))

(defn- store-panel
  [store-info store-history]
  (dom/section {}
    (dom/h2 {} "Evidence store "
      (dom/span {:className "muted"}
        "— store backend and persisted databook revisions"))
    (dom/div {:className "drill-tree" :style {:padding ".9rem 1rem"}}
      (dom/div {:className "trail-top"}
        (dom/strong {} "Evidence store")
        (dom/span {:className "status"}
          (kw-str (or (:store/backend store-info) "unknown"))))
      (ui-store-info store-info)
      (ui-store-history store-history))))

;; ---------------------------------------------------------------------------
;; Databook / Dashboard / mutations / guided review / Root
;; ---------------------------------------------------------------------------

(defsc Databook
  [this props]
  {:query [:databook/id :databook/title :databook/mode :databook/synthetic
           :databook/counts :databook/figures :databook/cutoff-warnings
           :databook/proof-of-cash :databook/drill-trees
           {:databook/claims (comp/get-query Claim)}
           {:databook/reviews (comp/get-query ClaimReview)}
           {:databook/findings (comp/get-query Finding)}]
   :initial-state {:databook/id nil
                   :databook/title nil
                   :databook/mode nil
                   :databook/synthetic false
                   :databook/counts {}
                   :databook/figures []
                   :databook/cutoff-warnings []
                   :databook/proof-of-cash {}
                   :databook/drill-trees []
                   :databook/claims []
                   :databook/reviews []
                   :databook/findings []}}
  (dom/div {}))

(def ui-databook (comp/factory Databook))

(defsc Dashboard
  [this props]
  {:query [{:dashboard/databook (comp/get-query Databook)}
           {:dashboard/store-info (comp/get-query StoreInfo)}
           {:dashboard/store-history (comp/get-query StoreHistory)}]
   :initial-state {:dashboard/databook {}
                   :dashboard/store-info {}
                   :dashboard/store-history {}}}
  (dom/div {}))

(def ui-dashboard (comp/factory Dashboard))

(defn load-dashboard!
  []
  (df/load! app :dashboard Dashboard
            {:marker :dashboard-load
             :post-action (fn [{:keys [app]}]
                            (swap! (::app/state-atom app)
                                   assoc :ui/error nil))}))

(defmutation save-finding-review
  [params]
  (action [{:keys [state]}]
    (let [finding-id (:finding-id params)]
      (swap! state (fn [s]
                     (-> s
                         (assoc :ui/notice nil
                                :ui/action-error nil)
                         (assoc-in [:finding/id finding-id :ui/saving?] true))))))
  (remote [env] true)
  (ok-action [{:keys [state]}]
    (let [finding-id (:finding-id params)]
      (swap! state (fn [s]
                     (-> s
                         (assoc :ui/notice "Review saved.")
                         (assoc-in [:finding/id finding-id :ui/saving?] false))))
      (load-dashboard!)))
  (error-action [{:keys [state result]}]
    (let [finding-id (:finding-id params)]
      (swap! state (fn [s]
                     (-> s
                         (assoc :ui/action-error
                                (or (get-in result [:body :error])
                                    (:error-text result)
                                    "Could not save review."))
                         (assoc-in [:finding/id finding-id :ui/saving?] false)))))))

(defmutation set-active-tab
  [params]
  (action [{:keys [state]}]
    (let [tab (or (:tab params) :statements)]
      (when (exists? js/window)
        (.replaceState js/history nil ""
                       (case tab
                         :proof-of-cash "#proof-of-cash"
                         :findings "#findings"
                         "#statements")))
      (swap! state assoc :ui/active-tab tab))))

(defmutation sync-active-tab
  [params]
  (action [{:keys [state]}]
    (swap! state assoc :ui/active-tab (or (:tab params) :statements))))

(defmutation set-selected-figure
  [params]
  (action [{:keys [state]}]
    (swap! state assoc :ui/selected-figure (:figure-id params))))

;; Guided review: auto-advance through a few statement figures, pause on
;; hover/focus, stop permanently on user interaction, disabled under reduced motion.
(defonce ^:private guided-review
  (atom {:timer nil :el nil :index 0 :stopped? false :listeners []}))

(defn- clear-guided-timer!
  []
  (when-let [timer (:timer @guided-review)]
    (js/clearTimeout timer))
  (swap! guided-review assoc :timer nil))

(defn- set-guided-attr!
  [value]
  (when-let [el (:el @guided-review)]
    (.setAttribute el "data-tour" value)))

(defn- start-guided-timer!
  [root]
  (clear-guided-timer!)
  (swap! guided-review assoc :timer
         (js/setTimeout
          (fn []
            (when-not (:stopped? @guided-review)
              (let [next-idx (mod (inc (or (:index @guided-review) 0))
                                  (count guided-figures))
                    figure-id (nth guided-figures next-idx)]
                (swap! guided-review assoc :index next-idx)
                (comp/transact! root
                                [(set-selected-figure
                                  {:figure-id figure-id})])
                (start-guided-timer! root))))
          4800)))

(defn- stop-guided-review!
  []
  (clear-guided-timer!)
  (set-guided-attr! "off")
  (swap! guided-review assoc :stopped? true))

(defn- pause-guided-review!
  []
  (when-not (:stopped? @guided-review)
    (clear-guided-timer!)
    (set-guided-attr! "paused")))

(defn- resume-guided-review!
  [root]
  (when-not (:stopped? @guided-review)
    (set-guided-attr! "on")
    (start-guided-timer! root)))

(defn- attach-guided-review!
  [root]
  (when-not (:stopped? @guided-review)
    (if-let [el (js/document.querySelector ".workspace-wrap")]
      (do
        (swap! guided-review assoc
               :el el :index 0 :stopped? false)
        (set-guided-attr! "on")
        (let [pause (fn [_] (pause-guided-review!))
              resume (fn [_] (resume-guided-review! root))
              focusout (fn [_] (js/setTimeout #(resume-guided-review! root) 0))
              stop (fn [_] (stop-guided-review!))]
          (.addEventListener el "mouseenter" pause)
          (.addEventListener el "mouseleave" resume)
          (.addEventListener el "focusin" pause)
          (.addEventListener el "focusout" focusout)
          (.addEventListener el "click" stop)
          (swap! guided-review assoc :listeners
                 [[el "mouseenter" pause]
                  [el "mouseleave" resume]
                  [el "focusin" pause]
                  [el "focusout" focusout]
                  [el "click" stop]]))
        (start-guided-timer! root))
      (let [attempts (:attempts @guided-review)]
        (when (< (or attempts 0) 80)
          (swap! guided-review assoc :attempts (inc (or attempts 0)))
          (js/setTimeout #(attach-guided-review! root) 100))))))

(defn- stop-guided-cleanup!
  []
  (clear-guided-timer!)
  (doseq [[el event handler] (:listeners @guided-review)]
    (.removeEventListener el event handler))
  (reset! guided-review
          {:timer nil :el nil :index 0 :stopped? false :listeners [] :attempts 0}))

(defn- header-badges
  [databook store-info]
  (let [mode (or (:databook/mode databook) "unknown")
        backend (or (:store/backend store-info) "unknown")
        synthetic? (true? (:databook/synthetic databook))]
    (dom/div {:className "badges"}
      (dom/span {:className "badge"} (str (kw-str mode) " mode"))
      (dom/span {:className "badge"} (if synthetic? "synthetic fixture" "live"))
      (dom/span {:className "badge"} (str (kw-str backend) " store"))
      (dom/span {:className "badge"} "read-only"))))

(defn- tab-button
  [this active-tab tab label hint]
  (dom/button {:type "button"
               :role "tab"
               :aria-selected (str (= active-tab tab))
               :className (str "tab" (when (= active-tab tab) " active"))
               :onClick (fn [_]
                          (comp/transact! this [(set-active-tab {:tab tab})]))}
    (dom/span {:className "tab-label"} label)
    (dom/span {:className "tab-hint"} hint)))

(defsc Root
  [this props]
  {:query [:ui/error :ui/notice :ui/action-error :ui/active-tab
           :ui/selected-figure
           [:ui.fulcro.client.data-fetch.load-markers/by-id '_]
           {:dashboard (comp/get-query Dashboard)}]
   :initial-state {:ui/error nil
                   :ui/notice nil
                   :ui/action-error nil
                   :ui/active-tab :statements
                   :ui/selected-figure "demo-revenue-refused"
                   :dashboard {}}
   :componentDidMount
   (fn [this]
     (let [reduced? (and (exists? js/window)
                         (.-matches (js/matchMedia
                                     "(prefers-reduced-motion: reduce)")))]
       (reset! guided-review
               {:timer nil :el nil :index 0 :stopped? false
                :listeners [] :attempts 0})
       (when-not reduced?
         (js/setTimeout
          (fn []
            (when-not (:stopped? @guided-review)
              (attach-guided-review! this)))
          900))))
   :componentWillUnmount
   (fn [_]
     (stop-guided-cleanup!))}
  (let [{:ui/keys [error notice action-error active-tab selected-figure]} props
        dashboard (:dashboard props)
        databook (:dashboard/databook dashboard)
        store-info (:dashboard/store-info dashboard)
        store-history (:dashboard/store-history dashboard)
        active-tab (keyword (or active-tab :statements))
        loading? (and (not error)
                      (nil? (:databook/id databook)))]
    (dom/div {:className "app-shell"}
      (dom/header {:className "masthead"}
        (dom/div {:className "masthead-top"}
          (dom/div {:className "wordmark"} "Fact Contract")
          (dom/div {:className "masthead-note"} "Modeled on QuickBooks & Plaid Sandbox APIs"))
        (dom/div {:className "credo"}
          (dom/p {:className "credo-line"}
            "Suspicion surfaced — for DD advisors to judge.")
          (dom/p {:className "credo-note"}
            "Inference · evidence chain · judgment")))
      (dom/nav {:className "tabs" :role "tablist"
                :aria-label "Fact Contract views"}
        (tab-button this active-tab :statements
                    "Statement review" "P&L + Balance sheet → evidence")
        (tab-button this active-tab :proof-of-cash
                    "Proof of cash" "Book ↔ bank bridge")
        (tab-button this active-tab :findings
                    "Findings & reviews" "Signals and advisor judgment"))
      (dom/main {}
        (when notice
          (dom/p {:className "notice"} notice))
        (when action-error
          (dom/p {:className "action-error"} action-error))
        (cond
          error
          (dom/p {:className "muted"}
            (str "Could not load data book: " error))

          loading?
          (dom/p {:className "muted"} "Loading data book…")

          :else
          (case active-tab
            :proof-of-cash
            (proof-of-cash-view databook)

            :findings
            (dom/div {}
              (findings-view databook)
              (store-panel store-info store-history))

            (statements-view this databook selected-figure))))
      (dom/footer {}
        "Synthetic demo data. "
        (dom/a {:href "/"} "Classic page")
        " · Store: "
        (dom/code {} (kw-str (or (:store/backend store-info) "unknown")))))))

(defn ^:export init
  "Entry point used by the shadow-cljs browser build."
  []
  (app/mount! app Root "app"))

(defn ^:export refresh
  "Called by shadow-cljs after hot code reload during development."
  []
  (app/mount! app Root "app")
  (comp/refresh-dynamic-queries! app))
