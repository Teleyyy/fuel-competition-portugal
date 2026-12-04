---
name: spatial-competition-measurement
description: Construct and QA approved geometry, routing, travel-time, and price-free behavioral-overlap measures. Use for CRS, candidate pairs, route states, and BCO implementation; do not choose the economically correct market or inference design.
---

# Spatial Competition Measurement

Use canonical `docs/` for approved populations and exposure choices. Operate in one declared mode: `geometry`, `routing`, or `behavioral-overlap`.

## Shared workflow

1. Validate coordinate ranges, axis order, CRS, units, geometry validity, and source provenance.
2. Freeze station ordering, candidate-pair rules, and coverage conditions; quantify or label approximation.
3. Preserve directed pair keys and self-exclusion. Never silently symmetrize.
4. Deliver exposure values together with status, provenance, and QA evidence before prices are introduced downstream.

For `routing`, read [references/routing-contract.md](references/routing-contract.md). Distinguish `routed`, `unreachable`, `fallback`, and `unresolved`; never replace one with another. Do not call an OSRM fastest-profile distance “shortest road distance” unless the objective proves that statement.

For `behavioral-overlap`, additionally read [references/behavioral-overlap.md](references/behavioral-overlap.md). Do not load that reference for ordinary geometry or routing work. BCO requires an approved price-free mathematical and allocation specification.

Use `scripts/Test-RouteLedger.ps1` for deterministic route-ledger checks.

## Stop and hand off

Stop the affected mode for unknown CRS, unverified graph/profile, unresolved coverage/fallback policy, candidate-recall failure, or incomplete BCO semantics. Geometry QA may continue if independent.

The research owner chooses population, thresholds, direction aggregation, network vintage/profile, access treatment, demand allocation, and BCO parameters. `applied-econometrics` owns covariance/inference; `station-identity-and-labeling` owns operator and semantic access labels.

## Outputs

Produce pair indices, route/status ledgers, graph/profile manifests, coverage and snap diagnostics, exposure tables, price-independence evidence, and decision packets for unresolved choices.

## Cross-chat handoff

For every substantive task, read and follow `docs/CROSS_CHAT_COORDINATION.md` before spatial work and update it before handoff. Keep approvals in `docs/DECISIONS.md` and unresolved choices in `docs/OPEN_QUESTIONS.md`; cite their IDs rather than duplicating them in the handoff.
