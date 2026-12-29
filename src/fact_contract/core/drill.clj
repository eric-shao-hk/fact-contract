(ns fact-contract.core.drill
  "Read-only core operations over claim nodes.

  Drill-down is a traversal of a claim's basis: composed children, compared
  sides, or terminal evidence. It is not the semantic shape itself; the shapes
  and constructors live in fact-contract.core.claim."
  (:require
   [clojure.spec.alpha :as s]
   [fact-contract.core.claim :as claim]))

(defn- ensure-valid-node!
  [node]
  (when-not (s/valid? ::claim/claim-node node)
    (throw (ex-info "Invalid claim node"
                    {:spec ::claim/claim-node
                     :value node
                     :explain (s/explain-data ::claim/claim-node node)})))
  node)

(defn status
  "Return the structural support status: :supported, :unknown, or :exception.

  The status propagates through composed and compared nodes. :supported means
  only that the local basis structure is supported at the claim's scope; it
  does not evaluate the basis rule. Rule execution lives in
  fact-contract.core.check, and this status does not mean an auditor or DD
  advisor has verified the claim as true."
  [node]
  (ensure-valid-node! node)
  (letfn [(basis-status [basis]
            (case (:basis/kind basis)
              :evidenced :supported
              :unknown :unknown
              :exception :exception
              :composed (let [statuses (map (comp basis-status :claim-node/basis)
                                            (:basis/children basis))]
                          (cond
                            (some #{:exception} statuses) :exception
                            (some #{:unknown} statuses) :unknown
                            :else :supported))
              :compared (let [statuses (map (comp basis-status :claim-node/basis)
                                            [(:basis/left basis)
                                             (:basis/right basis)])]
                          (cond
                            (some #{:exception} statuses) :exception
                            (some #{:unknown} statuses) :unknown
                            :else :supported))))]
    (basis-status (:claim-node/basis node))))

(defn supported?
  [node]
  (= :supported (status node)))

(defn evidence-refs
  "Collect all terminal evidence references in a claim node."
  [node]
  (ensure-valid-node! node)
  (letfn [(collect [basis]
            (case (:basis/kind basis)
              :evidenced (:basis/evidence-refs basis)
              :composed (vec (mapcat (comp collect :claim-node/basis)
                                     (:basis/children basis)))
              :compared (vec (mapcat (comp collect :claim-node/basis)
                                     [(:basis/left basis)
                                      (:basis/right basis)]))
              :unknown []
              :exception (vec (get-in basis [:basis/finding :finding/evidence-refs] []))))]
    (collect (:claim-node/basis node))))

(defn evidence-hashes
  "Return the set of content hashes of terminal evidence references in a claim
  node. This is the evidence version a check or review can bind to."
  [node]
  (set (map :evidence/content-hash (evidence-refs node))))
