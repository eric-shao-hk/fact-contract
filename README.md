# fact-contract

Vendor-neutral claim, evidence, accounting, and financial-DD forensics core
for Clojure.

## The 90-second story

Financial due diligence has two jobs: prove what a reported number is made of,
and surface what looks suspicious for the deal team to investigate.

Fact Contract treats every reported figure as a claim that must be composed
from contributing entries. Each entry carries an evidence reference. If every
contributing entry has provenance, the figure is **stated** with its exact sum
and evidence version. If any entry lacks provenance, the figure is **refused**:
no amount is shown, and the response names the missing entry ids. An empty
contribution set is also refused, never reported as zero.

The same evidence graph powers the second job. Howard Schilit-inspired
forensic patterns scan the source records for suspicious signals — period-end
manual journals, post-period credit memos, uncollected invoices, and
revenue/AR/cash divergence — and turn them into finding candidates with an
evidence path and a question for management. The system surfaces suspicion;
the DD advisor judges it.

That combination — source-level drill-down plus evidence-backed suspicion —
is the difference between a dashboard and an evidence contract. The fixture
demo shows both sides on one page:

- **Cash — stated**: 2,000.00 from 5 evidenced GL postings. Expand the
  drill-down to see the four-hop chain `reported figure → accounts → GL
  postings → evidence refs`.
- **Revenue — refused**: 3 contributing entries, 1 without provenance
  (`demo-invoice-1003`). The UI withholds the amount and displays the missing
  entry id; the API returns no `:figure/amount` key at all.
- **Proof of cash**: book and bank roll-forwards plus a reconciling bridge
  (`passed`), with named adjustments instead of silent balancing.
- **Forensic findings**: four Howard Schilit-inspired patterns emit finding
  candidates and questions for management, not automatic conclusions.
- **Advisor reviews**: conclusions are bound to reviewed evidence hashes and
  turn stale when evidence changes.

## Screenshots

### Statement review — Revenue refused

The P&L figure is withheld and names the missing entry; the evidence trail
shows the three contributing invoices, the one with no provenance, and the
cut-off support warning for INV-1003.

![Statement review showing Revenue withheld with its evidence trail and cut-off warning](doc/screenshots/01-statement-review-revenue.png)

### Statement review — Cash stated with Plaid bank side

The balance sheet Cash figure expands to its GL postings, then to the external
Plaid Checking and Savings balances and the book-to-bank bridge.

![Statement review showing Cash with ledger entries and Plaid bank corroboration](doc/screenshots/02-statement-review-cash.png)

### Proof of cash

Book and bank roll-forwards, closing balances, the explicit outstanding-check
bridge, and supporting claims/reviews.

![Proof of cash view](doc/screenshots/03-proof-of-cash.png)

### Findings & reviews

Forensic finding candidates with management questions, advisor review
workflow, and the evidence store.

![Findings and reviews view](doc/screenshots/04-findings-reviews.png)

## Refusal-aware figure contract

`fact-contract.core.figure` exposes a tagged map with two disjoint branches:

```clojure
;; Stated: every contributing entry has provenance
{:figure/id "demo-cash-stated"
 :figure/label "Cash"
 :figure/scope {...}
 :figure/status :stated
 :figure/amount 2000.00M
 :figure/entries 5
 :figure/evidence-version #{"hash-a" "hash-b"}}

;; Refused: no amount key, missing entries named
{:figure/id "demo-revenue-refused"
 :figure/label "Revenue — cut-off support"
 :figure/scope {...}
 :figure/status :refused
 :figure/reason :no-provenance
 :figure/of 3
 :figure/missing-entry-ids ["demo-invoice-1003"]
 :figure/message "Figure cannot be stated: 1 of 3 entries have no provenance (demo-invoice-1003)."}
```

Only `figure/stated-figure` and `figure/refused-figure` construct these
branches, and closed spec checks reject invalid states such as a refused
figure carrying an amount. The `refused` branch is not an error object; it is
a first-class answer that says what is missing.

## What is here

- `fact-contract.core.*` — claims, scopes, evidence refs, figures (stated /
  refused), drill, checks, review, evidence policy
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

## Prerequisites

- Java (JDK) and the Clojure CLI (`clojure`)
- Node.js and npm (for the Fulcro UI build)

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
npm install && npm run build:ui   # build the primary Fulcro UI first
clojure -M:demo                   # http://localhost:8080, in-memory store
clojure -M:demo 9090              # custom port
clojure -M:demo 8080 datomic      # optional durable Datomic Local store
```

**Primary entry point: `http://localhost:8080/fulcro`** — the Fulcro UI over
the Transit EQL graph remote. The root `/` redirects there, and the classic
page remains available at `/classic` as a fallback.

The primary Fulcro UI has three tabs:

- **Statement review** — P&L and Balance sheet tables built from the fixture
  figures. Select a figure to open its evidence trail, or see why a refused
  figure withholds its amount and which entry is missing.
- **Proof of cash** — book and bank roll-forwards, the explicit reconciling
  bridge, supporting account claims, and claim reviews.
- **Findings & reviews** — forensic finding candidates, the advisor review
  workflow, and the evidence store history.

The default demo is fixture-backed and uses an in-memory finding-review store,
so a restart resets reviews. The optional `datomic` profile persists databook
revisions and finding reviews with Datomic Local under
`~/.local/share/fact-contract/datomic` (override with
`FACT_CONTRACT_DATOMIC_DIR`).

Open:

- **`http://localhost:8080/fulcro` — primary Fulcro UI (requires the UI build
  above)**
- `http://localhost:8080/` — redirects to `/fulcro`
- `http://localhost:8080/classic` — classic fixture page (fallback)
- `http://localhost:8080/api/databook` — JSON fixture data book, including
  `:databook/figures` (stated and refused; refused figures have no
  `:figure/amount`)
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
- `doc/figure-contract.org` — refusal-aware figure shape, constructors, and
  invariants
- `doc/pattern-catalog.org` — forensic pattern thresholds, boundaries, TP/FP
  examples, and limitations
- `doc/demo-script.org` — presenter script for the 90-second fixture demo

## License

Distributed under the [Eclipse Public License 2.0](https://www.eclipse.org/legal/epl-2.0).
