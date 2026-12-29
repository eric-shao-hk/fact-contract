(ns fact-contract.core.drill
  "Read-only core operations over claim nodes.

  Drill-down is a traversal of a claim's basis: composed children, compared
  sides, or terminal evidence. It is not the semantic shape itself; the shapes
  and constructors live in fact-contract.core.claim.")

(defn status
  "Return :supported, :unknown, or :exception, propagating child status
  through composed and compared nodes.

  :supported only means the local basis is supported at the claim's scope;
  it does not mean an auditor or DD advisor has verified the claim as true."
  [node]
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
