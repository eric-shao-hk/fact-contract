(ns fact-contract.ui.core
  "Minimal Fulcro application shell served at /fulcro.

  The fixture demo page at / remains the vanilla fallback while this UI grows
  incrementally over the existing JSON API."
  (:require
   [com.fulcrologic.fulcro.application :as app]
   [com.fulcrologic.fulcro.components :as comp :refer [defsc]]
   [com.fulcrologic.fulcro.dom :as dom]
   [com.fulcrologic.fulcro.react.version18 :refer [with-react18]]))

(defonce app
  (-> (app/fulcro-app)
      (with-react18)))

(defsc Root [this {:ui/keys [message]}]
  {:query [:ui/message]
   :initial-state {:ui/message "Fulcro shell is running."}}
  (dom/div {:className "fulcro-shell"}
    (dom/header {:className "shell-header"}
      (dom/div {:className "shell-kicker"} "FACT CONTRACT")
      (dom/h1 "Forensic due diligence UI")
      (dom/p message)
      (dom/p {:className "shell-note"}
        "This is the Fulcro app shell. The classic fixture demo remains at "
        (dom/a {:href "/"} "the fallback page")
        "."))))

(defn ^:export init
  "Entry point used by the shadow-cljs browser build."
  []
  (app/mount! app Root "app"))

(defn ^:export refresh
  "Called by shadow-cljs after hot code reload during development."
  []
  (app/mount! app Root "app")
  (comp/refresh-dynamic-queries! app))
