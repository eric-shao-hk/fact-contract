# fact-contract

Vendor-neutral claim, evidence, accounting, and financial-DD forensics core
for Clojure.

## What is here

- `fact-contract.core.*` — claims, scopes, evidence refs, drill, checks,
  review, evidence policy
- `fact-contract.accounting.*` — cash roll-forward and proof-of-cash bridge
- `fact-contract.adapters.*` — pure QBO / Plaid data normalizers plus
  deterministic evidence refs
- `fact-contract.forensics.*` — Howard Schilit-inspired finding patterns
- `fact-contract.store.*` — memory and Datomic Local finding-review / databook stores
- `fact-contract.eql` — Transit EQL graph endpoint over the databook and store
- `fact-contract.ui.core` — Fulcro UI served at `/fulcro`
- `fact-contract.system` — Integrant fixture-backed demo runtime

The fixture demo is synthetic: it does not connect to QBO/Plaid, use
credentials, or call the network.

## Run tests

```bash
clojure -T:build test
```

## Build the Fulcro UI

```bash
npm install
npm run build:ui    # release build into resources/public/js/fulcro/
```

Generated UI bundles and `node_modules/` are ignored by git. For live
recompilation during UI work use `npm run watch:ui`.

## Run fixture demo

```bash
clojure -M:demo             # http://localhost:8080, in-memory store
clojure -M:demo 9090        # custom port
clojure -M:demo 8080 datomic # optional durable Datomic Local store
```

The default demo is fixture-backed and uses an in-memory finding-review store,
so a restart resets reviews. The optional `datomic` profile persists databook
revisions and finding reviews with Datomic Local under
`~/.local/share/fact-contract/datomic` (override with
`FACT_CONTRACT_DATOMIC_DIR`).

Open:

- `http://localhost:8080/` — classic fixture page (fallback)
- `http://localhost:8080/fulcro` — Fulcro UI (requires the UI build above)
- `http://localhost:8080/api/databook` — JSON fixture data book
- `GET http://localhost:8080/api/finding-reviews` — list finding reviews
- `POST http://localhost:8080/api/finding-reviews` — record a finding review
  with `finding-id`, `reviewer`, `conclusion`, optional `management-response`
  and `response-evidence-refs`
- `GET http://localhost:8080/api/databook/history` — persisted databook
  revisions (empty in memory mode)
- `GET http://localhost:8080/api/store/info` — active store backend and
  databook revision count
- `POST http://localhost:8080/api/eql` — Transit EQL endpoint used by the
  Fulcro remote for graph reads and the `save-finding-review` mutation

## Docs

- `doc/blueprint.org` — architecture and milestones
- `doc/claim-model-story.org` — narrative explanation of the model
- `doc/pattern-catalog.org` — forensic pattern thresholds, boundaries, TP/FP
  examples, and limitations
- `doc/demo-script.org` — presenter script for the forensic fixture demo

## License

Distributed under the [Eclipse Public License 2.0](https://www.eclipse.org/legal/epl-2.0).
