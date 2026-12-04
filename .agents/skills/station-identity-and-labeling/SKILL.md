---
name: station-identity-and-labeling
description: Build and review evidence-backed station identity, site, brand, operator, retailer-type, and access labels with temporal validity and human review. Do not use for routing matrices, regression choices, or raw parsing alone.
---

# Station Identity and Labeling

Use canonical `docs/` for approved taxonomies and decisions. Keep the source record, physical site, brand, operator, ownership, retailer type, access context, and competitive unit separate.

## Workflow

1. Name the requested label and the period it describes.
2. Preserve source records and assemble dated field-level evidence, contradictions, and gaps.
3. Generate candidates only with approved blocking or normalization rules. Inspect incompatible edges before accepting transitive groups.
4. Apply approved unambiguous rules; otherwise retain an explicit unresolved state.
5. Send ambiguous cases to a review queue containing evidence, alternatives, and consequences without price or regression results.
6. Record accepted human decisions as versioned overrides with validity intervals and reasons.
7. Audit both candidate edges and resulting entity groups using declared sampling strata.

Read [references/evidence-and-review.md](references/evidence-and-review.md) when constructing candidates, review queues, overrides, or validation samples. Use `scripts/Test-LabelReviewContract.ps1` to check queue and interval contracts.

## Boundaries

Never infer operator or ownership from brand alone. Do not use prices, significance, or model fit to settle labels. Do not backcast current labels, equate first price observation with opening, collapse co-located records automatically, or invent numeric confidence without a calibrated model.

Stop only the affected label or grouping when evidence conflicts, a taxonomy is missing, or aggregation changes the analytical unit. Routing/access computation belongs to `spatial-competition-measurement`; parsing and join mechanics belong to `research-data-governance`.

## Outputs

Return versioned labels, an evidence ledger, candidate/source-to-entity relations where authorized, an ambiguity queue, override history, and a validation report. Missing evidence remains visible and is not a negative label.

## Cross-chat handoff

For every substantive task, read and follow `docs/CROSS_CHAT_COORDINATION.md` before labeling work and update it before handoff. Keep approvals in `docs/DECISIONS.md` and unresolved choices in `docs/OPEN_QUESTIONS.md`; cite their IDs rather than duplicating them in the handoff.
