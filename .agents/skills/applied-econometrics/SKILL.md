---
name: applied-econometrics
description: Preflight or execute registered econometric designs with explicit estimands, samples, exposure, fixed effects, and inference. Use for diagnostics and approved models; do not clean data opportunistically, tune exposure by significance, or self-certify an audit.
---

# Applied Econometrics

Select one mode: `design-preflight` or `registered-execution`. Consult `docs/DECISIONS.md`, `docs/OPEN_QUESTIONS.md`, and the relevant frozen manifests.

## Design preflight

1. Name the estimand, unit, outcome, exposure, and identifying variation.
2. Check whether the proposed fixed effects absorb the target and whether interactions have support.
3. Reconcile sample, treatment paths, missingness, singleton behavior, clusters, and within variation.
4. Check estimator/software compatibility without changing the design to make software run.
5. Return readiness, blockers, diagnostics, and a decision packet. No coefficient is required.

Read [references/design-preflight.md](references/design-preflight.md) for the preflight contract.

## Registered execution

Run only a specification tied to owner-approved primary estimand, sample, exposure, model, inference, material exclusions, and causal interpretation. Preserve exact formula, FE, weights, covariance settings, corrections, environment, attrition, and exploration status.

Read [references/registered-execution.md](references/registered-execution.md) before model execution. Use `scripts/Test-AnalysisPlan.ps1` to validate the approval and specification contract.

## Boundaries

Diagnostics, support/variation checks, collinearity checks, registered robustness, falsification/placebo code, numerical replication, and unit tests may proceed autonomously when clearly labeled. Never switch estimator, sample, FE, covariance, treatment coding, or reporting because another version is significant. Never selectively report specifications or diagnostics. Never silently balance a panel or recode a changing dose.

Stop registered execution for an absorbed target, unsupported treatment path/estimator, missing primary approval, unverified event timing, or a material estimand/sample change. Hand historical evidence for station identity and event timing to `research-data-governance` and `station-identity-and-labeling`. Send independent review to `econometric-audit`.

## Cross-chat handoff

For every substantive task, read and follow `docs/CROSS_CHAT_COORDINATION.md` before execution and update it before handoff. Keep approvals in `docs/DECISIONS.md` and unresolved choices in `docs/OPEN_QUESTIONS.md`; cite their IDs rather than duplicating them in the handoff.
