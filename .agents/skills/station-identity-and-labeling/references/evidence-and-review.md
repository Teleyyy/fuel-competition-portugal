# Evidence and review contract

Load this reference for candidate linkage, station classification, overrides, or label validation.

## Separate objects

Keep source record, physical site, brand, legal operator, owner, retailer type, motorway/access context, and competitive unit in distinct fields/tables. A link at one level does not approve aggregation at another.

## Evidence states

Use categorical states such as `supported`, `conflicting`, `insufficient`, `not_applicable`, and `needs_review`. Do not translate missing evidence into a negative label. Store evidence source, observation date, claimed validity period, and contradictions.

## Review queue minimum

Each ambiguous case should identify the source record/group, label field, proposed value, alternatives, evidence references, unresolved reason, analytical consequence, and review status. Exclude prices, coefficients, p-values, and model rankings from adjudication packets.

Overrides are append-only and include old/new value, field, rationale, reviewer, decision date, evidence, and validity interval. Reject overlapping active decisions for the same entity and field unless the conflict is explicit and unresolved.

Report validation separately for probability samples and targeted difficult strata. Pair-level accuracy does not certify entity clusters; inspect incompatible edges and group composition.
