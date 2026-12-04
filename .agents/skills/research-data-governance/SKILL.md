---
name: research-data-governance
description: Validate research-file identity, schemas, row accounting, keys, joins, equivalence, and derived-data lineage. Use for data intake and reproducibility checks; do not use to decide station identity, competitor definitions, or econometric specifications.
---

# Research Data Governance

Follow the repository-wide rules in `AGENTS.md` and current decisions in `docs/`. Treat legacy intake as evidence, not current policy.

## Workflow

1. Bound the requested data product and its dependency closure.
2. Verify input path, byte size, hash, format, and declared provenance before using historical counts.
3. Profile parsing and identifiers without coercing source values. Define the physical key and expected join cardinality.
4. Reconcile source rows into accepted plus rejected records. Persist rejection reasons; rejection is not scientific authorization to exclude.
5. Report duplicate keys, prospective join multiplication, matches, and both anti-joins separately.
6. Compare values as well as counts when checking equivalence or serialization changes.
7. Emit lineage linking inputs, code/configuration, approvals, warnings, and output hashes.

Read [references/integrity-checks.md](references/integrity-checks.md) when implementing or reviewing ingestion, joins, equivalence, or manifests. Use `scripts/Test-LineageContract.ps1` for deterministic contract checks.

## Stop and hand off

Stop the affected downstream use when source identity, parsing, row reconciliation, key cardinality, or required lineage cannot be verified. Preserve diagnostic artifacts.

Hand economic station identity to `station-identity-and-labeling`, exposure definitions to `spatial-competition-measurement`, and model choices to `applied-econometrics`. Never force counts to match a historical report by dropping records.

## Outputs

Produce the smallest relevant set of: file manifest, schema/key contract, reject ledger, duplicate report, matched table, left/right anti-joins, equivalence report, and derived-artifact manifest. Mark facts, historical claims, warnings, and blocked uses distinctly.

## Cross-chat handoff

For every substantive task, read and follow `docs/CROSS_CHAT_COORDINATION.md` before data work and update it before handoff. Keep approvals in `docs/DECISIONS.md` and unresolved choices in `docs/OPEN_QUESTIONS.md`; cite their IDs rather than duplicating them in the handoff.
