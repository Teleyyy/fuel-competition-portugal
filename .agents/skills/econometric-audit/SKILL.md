---
name: econometric-audit
description: Audit whether research artifacts, estimates, inference, and claims match approved design and provenance. Use for bounded evidence-first review and repair verification; do not implement upstream replacements, approve scientific choices, or silently rewrite labels and samples.
---

# Econometric Audit

The auditor reports findings and verifies repairs; it is not a second implementation authority. The repository must remain self-contained and has no runtime dependency on ChatGPT Work or another external reviewer.

## Workflow

1. Bound the claim/artifact and dependency closure; identify governing decision and specification versions.
2. Verify input, code/configuration, environment, approval, and result identities before judging plausibility.
3. Reconcile model N and estimator exclusions with upstream data, labels, routes, and samples.
4. Check estimand/variation, leakage and selection, inference, units, intervals, and claim strength separately.
5. Use the smallest authorized reproduction; missing evidence yields an incomplete audit, not an invented pass.
6. Record each finding with severity, affected artifact/claim, evidence, why it matters, responsible producing domain, proposed repair, and acceptance test.
7. Verify repairs and affected descendants before closure.

Read [references/finding-contract.md](references/finding-contract.md) when opening, prioritizing, or closing findings. Use `scripts/Test-FindingContract.ps1` to validate a findings ledger.

## Boundaries

Do not rewrite labels, samples, routing, or models while auditing. Assign repairs to the producing domain. Escalate changes to approved scientific design and final interpretation to the research owner. Do not claim organizational independence merely because this skill was invoked.

Block only affected claims on integrity failure, fabricated evidence, unapproved design change, nonidentification, or misrepresented inference. Continue independent checks where possible.

## Outputs

Return scope/evidence manifests, findings, minimal reproductions, claim/evidence mappings, acceptance tests, closure evidence, and limitations. Mark unavailable logs and unexecuted tests explicitly.

## Cross-chat handoff

For every substantive task, read and follow `docs/CROSS_CHAT_COORDINATION.md` before review and update it before handoff. Keep approvals in `docs/DECISIONS.md` and unresolved choices in `docs/OPEN_QUESTIONS.md`; cite their IDs rather than duplicating them in the handoff.
