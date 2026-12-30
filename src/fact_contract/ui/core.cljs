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


(declare save-finding-review Dashboard load-dashboard!)

(defonce app
  (-> (app/fulcro-app
       {:remotes {:remote (fhr/fulcro-http-remote {:url "/api/eql"})}
        :client-did-mount (fn [_] (load-dashboard!))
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
;; Read-only drill tree helpers (nested drill nodes stay a scalar map)
;; ---------------------------------------------------------------------------

(defn- render-drill-node
  [node depth]
  (let [kind (:drill/basis-kind node)
        status (:drill/status node)
        rule (:drill/rule node)
        refs (:drill/evidence-refs node)
        children (:drill/children node)]
    (dom/details {:className "drill-node"
                  :key (:drill/claim-id node)
                  :open (< depth 2)}
      (dom/summary {}
        (dom/span {:className "drill-label"} (str (:drill/label node)))
        (dom/span {:className "drill-value"} (str "= " (:drill/value node)))
        (dom/span {:className "kind"} (kw-str kind))
        (dom/span {:className (str "status " (status-class status))}
          (kw-str status)))
      (dom/div {:className "drill-body"}
        (dom/div {:className "meta"}
          (str (:drill/claim-id node)
               " · " (kw-str (:drill/assertion node))
               (when rule
                 (str " · rule " (kw-str (:rule/id rule)) " "
                      (kw-str (:rule/version rule))))))
        (evidence-chips refs)
        (mapv #(render-drill-node % (inc depth)) children)))))

(defn- render-drill-tree
  [tree]
  (let [report (:drill/check-report tree)
        outcome (:check-report/outcome report)]
    (dom/div {:className "drill-tree" :key (:drill/tree-id tree)}
      (dom/div {:className "drill-head"}
        (dom/strong {} (str (:drill/title tree)))
        (dom/span {:className (str "status " (status-class outcome))}
          (str (kw-str outcome) " · "
               (:check-report/result-count report) " checks")))
      (render-drill-node (:drill/root tree) 0))))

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

(defn- render-figure
  [figure]
  (let [refused? (= :refused (:figure/status figure))
        status (:figure/status figure)
        scope (:figure/scope figure)]
    (dom/article {:className "figure"
                  :data-status (kw-str status)
                  :key (:figure/id figure)}
      (dom/div {:className "figure-head"}
        (dom/strong {} (str (:figure/label figure)))
        (dom/span {:className (str "status " (if refused? "refused" "passed"))}
          (kw-str status)))
      (if refused?
        (dom/div {:className "withheld"}
          (dom/div {:className "withhold-label"} "Amount withheld")
          (dom/div {:className "meta"} (:figure/message figure))
          (dom/div {:className "meta"}
            (str "Reason: " (kw-str (:figure/reason figure))
                 " · entries: " (:figure/of figure)))
          (dom/div {:className "chips"}
            (mapv (fn [entry-id]
                    (dom/span {:className "chip" :key entry-id}
                      (str "missing: " entry-id)))
                  (:figure/missing-entry-ids figure))))
        (dom/div {}
          (dom/div {:className "figure-value"}
            (str (:figure/amount figure)))
          (dom/div {:className "meta"}
            (str (:figure/entries figure) " contributing entries · evidence version:"))
          (dom/div {:className "chips"}
            (mapv (fn [hash]
                    (dom/span {:className "chip" :key hash}
                      (short-hash hash)))
                  (:figure/evidence-version figure)))))
      (dom/div {:className "meta"}
        (str (scope-summary scope) " · " (:figure/id figure))))))

(defn- render-figures
  [figures]
  (if (seq figures)
    (dom/div {:className "figure-grid"}
      (mapv render-figure figures))
    (dom/p {:className "muted"} "No reported figures.")))

(defn- render-proof-of-cash
  [poc]
  (if-not (:proof-of-cash/id poc)
    (dom/p {:className "muted"}
      (str (or (:proof-of-cash/reason poc) "Not available")))
    (let [adjustments (:proof-of-cash/adjustments poc)
          items [["Overall" (:proof-of-cash/outcome poc)]
                 ["Book side" (:proof-of-cash/book-outcome poc)]
                 ["Bank side" (:proof-of-cash/bank-outcome poc)]
                 ["Bridge" (:proof-of-cash/bridge-outcome poc)]]]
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
;; Databook / Dashboard / Root
;; ---------------------------------------------------------------------------

(defsc Databook
  [this props]
  {:query [:databook/id :databook/title :databook/mode :databook/synthetic
           :databook/counts :databook/figures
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
                   :databook/proof-of-cash {}
                   :databook/drill-trees []
                   :databook/claims []
                   :databook/reviews []
                   :databook/findings []}}
  (let [{:databook/keys [title mode synthetic counts figures drill-trees
                         findings claims reviews proof-of-cash]} props]
    (dom/div {}
      (dom/section {}
        (dom/div {:className "cards"}
          (mapv (fn [[label value]]
                  (dom/div {:className "card" :key label}
                    (dom/div {:className "label"} label)
                    (dom/div {:className "value"} (kw-str value))))
                [["Claims" (or (:claims counts) 0)]
                 ["Figures" (or (:figures counts) 0)]
                 ["Withheld" (or (:refused-figures counts) 0)]
                 ["Drill trees" (count drill-trees)]
                 ["Findings" (or (:findings counts) 0)]
                 ["Claim reviews" (or (:reviews counts) 0)]
                 ["Proof of cash"
                  (kw-str (or (:proof-of-cash/outcome proof-of-cash) "—"))]])))
      (dom/section {}
        (dom/h2 {} "Reported figures "
          (dom/span {:className "muted"}
            "— stated only when every contributing entry has provenance"))
        (render-figures figures))
      (dom/section {}
        (dom/h2 {}
          "Drill-down "
          (dom/span {:className "muted"}
            "— reported figure → accounts → GL postings → evidence refs"))
        (if (seq drill-trees)
          (dom/div {} (mapv render-drill-tree drill-trees))
          (dom/p {:className "muted"} "No drill trees.")))
      (dom/section {}
        (dom/h2 {} "Forensic findings "
          (dom/span {:className "muted"}
            "— finding candidate → question → advisor review"))
        (if (seq findings)
          (mapv ui-finding findings)
          (dom/p {:className "muted"} "No findings.")))
      (dom/section {}
        (dom/h2 {} "Proof of cash")
        (render-proof-of-cash (or proof-of-cash {})))
      (dom/section {}
        (dom/h2 {} "Claims")
        (if (seq claims)
          (dom/div {:className "two-col"} (mapv ui-claim claims))
          (dom/p {:className "muted"} "No claims.")))
      (dom/section {}
        (dom/h2 {} "Claim reviews "
          (dom/span {:className "muted"} "— current vs stale"))
        (if (seq reviews)
          (dom/div {:className "two-col"} (mapv ui-claim-review reviews))
          (dom/p {:className "muted"} "No claim reviews."))))))

(def ui-databook (comp/factory Databook))

(defsc Dashboard
  [this props]
  {:query [{:dashboard/databook (comp/get-query Databook)}
           {:dashboard/store-info (comp/get-query StoreInfo)}
           {:dashboard/store-history (comp/get-query StoreHistory)}]
   :initial-state {:dashboard/databook {}
                   :dashboard/store-info {}
                   :dashboard/store-history {}}}
  (let [{:dashboard/keys [databook store-info store-history]} props]
    (dom/div {}
      (ui-databook databook)
      (dom/section {}
        (dom/h2 {} "Evidence store "
          (dom/span {:className "muted"}
            "— store backend and persisted databook revisions"))
        (dom/div {:className "drill-tree"}
          (dom/div {:className "drill-head"}
            (dom/strong {} "Evidence store")
            (dom/span {:className "status"}
              (kw-str (or (:store/backend store-info) "unknown"))))
          (ui-store-info store-info)
          (ui-store-history store-history))))))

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

(defn- header-badges
  [databook store-info]
  (let [mode (or (:databook/mode databook) "unknown")
        backend (or (:store/backend store-info) "unknown")
        synthetic? (true? (:databook/synthetic databook))]
    (dom/div {:className "badges"}
      (dom/span {:className "badge"} (str (kw-str mode) " mode"))
      (dom/span {:className "badge"} (if synthetic? "synthetic fixtures" "live"))
      (dom/span {:className "badge"} (str (kw-str backend) " store"))
      (dom/span {:className "badge"} "read-only"))))

(defsc Root
  [this props]
  {:query [:ui/error :ui/notice :ui/action-error
           [:ui.fulcro.client.data-fetch.load-markers/by-id '_]
           {:dashboard (comp/get-query Dashboard)}]
   :initial-state {:ui/error nil
                   :ui/notice nil
                   :ui/action-error nil
                   :dashboard {}}}
  (let [{:ui/keys [error notice action-error]} props
        dashboard (:dashboard props)
        markers (get props
                     :ui.fulcro.client.data-fetch.load-markers/by-id)
        databook (:dashboard/databook dashboard)
        store-info (:dashboard/store-info dashboard)
        title (or (:databook/title databook)
                  "Fact Contract Fixture Data Book")
        mode (or (:databook/mode databook) "unknown")
        loading? (and (not error)
                      (nil? (:databook/id databook)))]
    (dom/div {:className "app-shell"}
      (dom/header {}
        (dom/div {}
          (dom/h1 {}
            "Fact Contract "
            (dom/span {:className "muted"}
              "— Forensic Due Diligence Demo"))
          (dom/div {:className "sub"}
            "Claim-first evidence, accounting roll-forward, and forensic finding candidates for financial due diligence.")
          (dom/div {:className "sub"}
            (dom/span {:className "muted"} title)))
        (header-badges databook store-info))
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
          (ui-dashboard dashboard)))
      (dom/footer {}
        "Synthetic fixture data. "
        (dom/a {:href "/"} "Open the classic fixture page")
        " · Data: "
        (dom/code {} (kw-str mode))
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
