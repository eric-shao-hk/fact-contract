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
- `fact-contract.system` — Integrant fixture-backed demo runtime

The fixture demo is synthetic: it does not connect to QBO/Plaid, use
credentials, or call the network.

## Run tests

```bash
clojure -T:build test
```

## Run fixture demo

```bash
clojure -M:demo        # http://localhost:8080
clojure -M:demo 9090   # custom port
```

Open:

- `http://localhost:8080/` — minimal page
- `http://localhost:8080/api/databook` — JSON fixture data book
- `GET http://localhost:8080/api/finding-reviews` — list finding reviews
- `POST http://localhost:8080/api/finding-reviews` — record a finding review
  with `finding-id`, `reviewer`, `conclusion`, optional `management-response`

## Docs

- `doc/blueprint.org` — architecture and milestones
- `doc/claim-model-story.org` — narrative explanation of the model
- `doc/demo-script.org` — presenter script for the forensic fixture demo

## License

Distributed under the [Eclipse Public License 2.0](https://www.eclipse.org/legal/epl-2.0).
