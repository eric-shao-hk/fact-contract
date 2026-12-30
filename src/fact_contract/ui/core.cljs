(ns fact-contract.ui.core
  "Fulcro application served at /fulcro.

  The fixture demo page at / remains the vanilla fallback while this UI grows
  incrementally over the existing JSON API."
  (:require
   [com.fulcrologic.fulcro.algorithms.merge :as merge]
   [com.fulcrologic.fulcro.application :as app]
   [com.fulcrologic.fulcro.components :as comp :refer [defsc]]
   [com.fulcrologic.fulcro.dom :as dom]
   [com.fulcrologic.fulcro.react.version18 :refer [with-react18]]))

(defonce app
  (-> (app/fulcro-app)
      (with-react18)))

(defn- json->clj
  [data]
  (js->clj data :keywordize-keys true))

(defn- get-json
  [path]
  (-> (js/fetch path)
      (.then (fn [response]
               (when-not (.-ok response)
                 (throw (js/Error. (str "Request failed: " path))))
               (.json response)))
      (.then json->clj)))

(declare Root)

(defn merge-root!
  [data]
  (merge/merge! app data (comp/get-query Root)))

(defn load-databook!
  []
  (merge-root! {:ui/error nil})
  (-> (js/Promise.all
       (to-array [(get-json "/api/databook")
                  (get-json "/api/finding-reviews")
                  (get-json "/api/store/info")
                  (get-json "/api/databook/history")]))
      (.then (fn [[databook review-list store-info history]]
               (merge-root! {:ui/databook databook
                             :ui/finding-reviews (:finding-reviews review-list)
                             :ui/store-info store-info
                             :ui/store-history (:databook/revisions history)
                             :ui/loading? false
                             :ui/error nil})))
      (.catch (fn [error]
                (merge-root! {:ui/loading? false
                              :ui/error (or (.-message error) (str error))})))))

(defn- status-class
  [status]
  (-> (or status "open")
      str
      (.toLowerCase)))

(defsc Summary [this {:ui/keys [databook loading? error]}]
  {:query [:ui/loading? :ui/error :ui/databook]
   :ident (fn [] [:component/id :summary])}
  (let [counts (or (:databook/counts databook) {})
        poc (or (:databook/proof-of-cash databook) {})
        cards [["Claims" (or (:claims counts) 0)]
               ["Drill trees" (count (:databook/drill-trees databook))]
               ["Findings" (or (:findings counts) 0)]
               ["Claim reviews" (or (:reviews counts) 0)]
               ["Proof of cash" (or (:proof-of-cash/outcome poc) "—")]]]
    (cond
      loading? (dom/p {:className "muted"} "Loading data book…")
      error (dom/p {:className "muted"} (str "Could not load data book: " error))
      :else
      (dom/div {:className "cards"}
        (mapv (fn [[label value]]
                (dom/div {:className "card" :key label}
                  (dom/div {:className "label"} label)
                  (dom/div {:className "value"} (str value))))
              cards)))))

(def ui-summary (comp/factory Summary))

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
        (dom/span {:className "kind"} (str kind))
        (dom/span {:className (str "status " (status-class status))}
          (str status)))
      (dom/div {:className "drill-body"}
        (dom/div {:className "meta"}
          (str (:drill/claim-id node)
               " · " (:drill/assertion node)
               (when rule
                 (str " · rule " (:rule/id rule) " " (:rule/version rule)))))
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
          (str outcome " · " (:check-report/result-count report) " checks")))
      (render-drill-node (:drill/root tree) 0))))

(defn- header-badges
  [databook store-info]
  (let [mode (or (:databook/mode databook) "unknown")
        backend (or (:store/backend store-info) "unknown")
        synthetic? (true? (:databook/synthetic databook))]
    (dom/div {:className "badges"}
      (dom/span {:className "badge"} (str mode " mode"))
      (dom/span {:className "badge"} (if synthetic? "synthetic fixtures" "live"))
      (dom/span {:className "badge"} (str backend " store"))
      (dom/span {:className "badge"} "read-only"))))

(defn- short-hash
  [hash]
  (when (string? hash)
    (if (> (count hash) 16)
      (str (subs hash 0 16) "…")
      hash)))

(defn- render-store-history
  [store-info store-history]
  (let [backend (or (:store/backend store-info) "unknown")
        revisions (or store-history [])]
    (dom/div {:className "drill-tree"}
      (dom/div {:className "drill-head"}
        (dom/strong {} "Evidence store")
        (dom/span {:className "status"} (str backend)))
      (dom/div {:className "meta"}
        (str "Databook: " (or (:databook/id store-info) "—")
             " · revisions: " (count revisions)))
      (if (seq revisions)
        (mapv (fn [revision]
                (dom/div {:className "review-history-item"
                          :key (str (:databook/revision-id revision))}
                  (dom/div {:className "line"}
                    (dom/strong {} (str (:databook/title revision)))
                    (dom/span {:className "status passed"}
                      (str (:databook/mode revision))))
                  (dom/div {:className "meta"}
                    (str "Stored " (:databook/stored-at revision)
                         " · hash " (short-hash
                                     (:databook/content-hash revision))))
                  (dom/div {:className "meta"}
                    (str "Findings: "
                         (get-in revision [:databook/counts :findings] 0)
                         " · Claims: "
                         (get-in revision [:databook/counts :claims] 0)))))
              revisions)
        (dom/p {:className "muted"}
          "In-memory store: finding reviews and databook revisions reset on restart.")))))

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
                    (dom/div {:className "value"} (str value))))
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

(defn- render-claim
  [claim]
  (dom/article {:className "claim" :key (:claim/id claim)}
    (dom/h3 {}
      (str (:claim/label claim) " ")
      (dom/span {:className "value"} (str "= " (:claim/value claim))))
    (dom/div {:className "meta"}
      (str (:claim/id claim) " · " (:claim/assertion claim)
           " · " (:claim/owner claim)))
    (evidence-chips (:claim/evidence claim))))

(defn- render-claim-review
  [review]
  (let [status (:review/status review)]
    (dom/article {:className "review" :key (:review/id review)}
      (dom/div {:className "line"}
        (dom/strong {} (str (:review/id review)))
        (dom/span {:className (str "status " (status-class status))}
          (str status)))
      (dom/div {:className "meta"}
        (str (:review/target-claim-id review)
             " @ " (:review/target-claim-version review)
             " · " (:review/conclusion review)))
      (dom/div {:className "meta"}
        (str "Reviewer: " (:review/reviewer review)
             " · " (:review/reviewed-at review))))))

(defn- save-review!
  [finding-id conclusion reviewer management-response]
  (merge-root! {:ui/saving finding-id
                :ui/notice nil
                :ui/action-error nil})
  (let [payload (clj->js {"finding-id" finding-id
                          "reviewer" reviewer
                          "conclusion" conclusion
                          "management-response" management-response})]
    (-> (js/fetch "/api/finding-reviews"
                  (clj->js {:method "POST"
                            :headers {"Content-Type" "application/json"}
                            :body (js/JSON.stringify payload)}))
        (.then (fn [response]
                 (-> (.json response)
                     (.then (fn [body]
                              {:ok (.-ok response)
                               :body (json->clj body)})))))
        (.then (fn [{:keys [ok body]}]
                 (if ok
                   (do
                     (merge-root! {:ui/saving nil
                                   :ui/notice "Review saved."
                                   :ui/action-error nil})
                     (load-databook!))
                   (merge-root! {:ui/saving nil
                                 :ui/action-error
                                 (or (:error body) "Could not save review.")}))))
        (.catch (fn [error]
                  (merge-root! {:ui/saving nil
                                :ui/action-error
                                (or (.-message error) (str error))}))))))

(defn- render-review-history
  [reviews]
  (when (seq reviews)
    (dom/div {:className "review-history"}
      (dom/div {:className "meta"}
        (str "Review history (" (count reviews) ")"))
      (mapv (fn [entry]
              (let [review (:finding-review entry)
                    status (:finding-review/status entry)
                    response (:finding-review/management-response review)
                    response-refs (:finding-review/response-evidence-refs review)
                    hashes (:finding-review/reviewed-evidence-hashes review)]
                (dom/div {:className "review-history-item"
                          :key (:finding-review/id review)}
                  (dom/div {:className "line"}
                    (dom/strong {} (str (:finding-review/reviewer review)))
                    (dom/span {:className (str "status " (status-class status))}
                      (str status)))
                  (dom/div {:className "meta"}
                    (str (:finding-review/conclusion review)
                         " · " (:finding-review/reviewed-at review)
                         " · " (:finding-review/id review)))
                  (when (seq response)
                    (dom/div {:className "response"}
                      (dom/strong {} "Management response: ")
                      (str response)))
                  (when (seq response-refs)
                    (dom/div {:className "chips evidence"}
                      (map-indexed
                       (fn [i ref]
                         (dom/span {:className "chip" :key i}
                           (str (:evidence/source-tier ref) " · "
                                (:evidence/record-type ref) ":"
                                (:evidence/record-id ref))))
                       response-refs)))
                  (when (seq hashes)
                    (dom/div {:className "meta"}
                      (str "Bound to " (count hashes)
                           " reviewed evidence hash(es)"))))))
            (reverse
             (sort-by #(get-in % [:finding-review :finding-review/reviewed-at])
                      reviews))))))

(defn- render-finding
  [finding saving reviews]
  (let [finding-id (:finding/id finding)
        status (:finding/status finding)
        rule (:finding/rule finding)
        evidence-refs (:finding/evidence-refs finding)
        saving? (= saving finding-id)]
    (dom/article {:className "finding"
                  :data-status (status-class status)
                  :key finding-id}
      (dom/div {:className "finding-head"}
        (dom/span {:className "type"} (str (:finding/type finding)))
        (dom/span {:className (str "status " (status-class status))}
          (str (or status "open"))))
      (dom/h3 {} (str (:finding/message finding)))
      (dom/p {:className "question"}
        (dom/strong {} "Question for management: ")
        (str (:finding/question finding)))
      (dom/div {:className "meta"}
        (str "Rule: " (:rule/id rule) " / " (:rule/version rule)
             " · ID: " finding-id))
      (evidence-chips evidence-refs)
      (dom/form {:className "review-form"
                 :onSubmit (fn [event]
                             (.preventDefault event)
                             (let [form (.-currentTarget event)
                                   data (js/FormData. form)]
                               (save-review!
                                finding-id
                                (.get data "conclusion")
                                (or (.get data "reviewer") "demo-advisor")
                                (or (.get data "management-response") ""))))}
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
      (render-review-history reviews))))

(defsc Root [this {:ui/keys [databook finding-reviews store-info store-history
                             loading? error saving notice action-error]}]
  {:query [:ui/loading? :ui/error :ui/databook :ui/finding-reviews
           :ui/store-info :ui/store-history
           :ui/saving :ui/notice :ui/action-error]
   :initial-state {:ui/loading? true
                   :ui/error nil
                   :ui/databook nil
                   :ui/finding-reviews []
                   :ui/store-info nil
                   :ui/store-history []
                   :ui/saving nil
                   :ui/notice nil
                   :ui/action-error nil}}
  (let [title (or (:databook/title databook) "Fact Contract Fixture Data Book")
        mode (or (:databook/mode databook) "unknown")]
    (dom/div {:className "app-shell"}
      (dom/header {}
        (dom/div {}
          (dom/h1 {}
            "Fact Contract "
            (dom/span {:className "muted"} "— Forensic Due Diligence Demo"))
          (dom/div {:className "sub"}
            "Claim-first evidence, accounting roll-forward, and forensic finding candidates for financial due diligence.")
          (dom/div {:className "sub"}
            (dom/span {:className "muted"} title)))
        (header-badges databook store-info))
      (dom/main {}
        (dom/section {}
          (ui-summary {:ui/databook databook :ui/loading? loading? :ui/error error}))
        (dom/section {}
          (dom/h2 {}
            "Drill-down "
            (dom/span {:className "muted"}
              "— reported figure → accounts → GL postings → evidence refs"))
          (cond
            loading? (dom/p {:className "muted"} "Loading drill-down…")
            error (dom/p {:className "muted"} (str "Could not load data book: " error))
            :else
            (let [trees (:databook/drill-trees databook)]
              (if (seq trees)
                (dom/div {} (mapv render-drill-tree trees))
                (dom/p {:className "muted"} "No drill trees.")))))
        (dom/section {}
          (dom/h2 {} "Forensic findings "
            (dom/span {:className "muted"}
              "— finding candidate → question → advisor review"))
          (cond
            loading? (dom/p {:className "muted"} "Loading findings…")
            error (dom/p {:className "muted"} (str "Could not load data book: " error))
            :else
            (dom/div {}
              (when notice
                (dom/p {:className "notice"} notice))
              (when action-error
                (dom/p {:className "action-error"} action-error))
              (let [findings (:databook/findings databook)
                    reviews-by-finding
                    (group-by #(get-in % [:finding-review
                                          :finding-review/finding-id])
                              finding-reviews)]
                (if (seq findings)
                  (mapv #(render-finding %
                                         saving
                                         (get reviews-by-finding
                                              (:finding/id %)))
                        findings)
                  (dom/p {:className "muted"} "No findings."))))))
        (dom/section {}
          (dom/h2 {} "Evidence store "
            (dom/span {:className "muted"}
              "— store backend and persisted databook revisions"))
          (cond
            loading? (dom/p {:className "muted"} "Loading store info…")
            error (dom/p {:className "muted"} (str "Could not load store info: " error))
            :else (render-store-history store-info store-history)))
        (dom/section {}
          (dom/h2 {} "Proof of cash")
          (cond
            loading? (dom/p {:className "muted"} "Loading proof of cash…")
            error (dom/p {:className "muted"} (str "Could not load data book: " error))
            :else (render-proof-of-cash (or (:databook/proof-of-cash databook) {}))))
        (dom/section {}
          (dom/h2 {} "Claims")
          (cond
            loading? (dom/p {:className "muted"} "Loading claims…")
            error (dom/p {:className "muted"} (str "Could not load data book: " error))
            :else
            (let [claims (:databook/claims databook)]
              (if (seq claims)
                (dom/div {:className "two-col"} (mapv render-claim claims))
                (dom/p {:className "muted"} "No claims.")))))
        (dom/section {}
          (dom/h2 {} "Claim reviews " (dom/span {:className "muted"} "— current vs stale"))
          (cond
            loading? (dom/p {:className "muted"} "Loading claim reviews…")
            error (dom/p {:className "muted"} (str "Could not load data book: " error))
            :else
            (let [reviews (:databook/reviews databook)]
              (if (seq reviews)
                (dom/div {:className "two-col"} (mapv render-claim-review reviews))
                (dom/p {:className "muted"} "No claim reviews."))))))
      (dom/footer {}
        "Synthetic fixture data. "
        (dom/a {:href "/"} "Open the classic fixture page")
        " · Data: "
        (dom/code {} mode)
        " · Store: "
        (dom/code {} (or (:store/backend store-info) "unknown"))))))

(defn ^:export init
  "Entry point used by the shadow-cljs browser build."
  []
  (app/mount! app Root "app")
  (load-databook!))

(defn ^:export refresh
  "Called by shadow-cljs after hot code reload during development."
  []
  (app/mount! app Root "app")
  (comp/refresh-dynamic-queries! app))
