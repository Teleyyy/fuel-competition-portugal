---
name: r-scientific-visualisation
description: Build, revise and inspect reproducible R scientific figures and styled tables for Beyond Distance, including Positron previews and LaTeX exports. Use for chart selection, ggplot2 styling and export QA, not for choosing estimators, cleaning data or defining station identities.
metadata:
  version: "2.1.0-project"
---

# Scientific visualization in R

## Authority and references

Follow AGENTS.md and canonical decisions. Own presentation only; consume validated summaries or approved model outputs. Scientific choices belong to their existing research skills. Artifacts are English; owner explanations are Polish.

Read [project integration](references/project-integration.md) on first use. Use [design system](references/design-system.md) and [house style](references/house-style.md) for styling. Consult [chart selection](references/chart-selection.md) when selecting a chart, [econometrics](references/econometrics.md) for model graphics, [tables](references/tables.md) for tables. These are presentation preferences, not additional scientific authority.

## Workflow

1. Establish question, observational unit, units, aggregation/weights, dates, missingness and comparison from documented inputs. A short contract in code/caption suffices; do not preselect a desired result.
2. Follow D-026: develop on reproducible smaller inputs or cached summaries. For styling the 2025 charts use the 1,460-row daily summary, not full history. Preserve one parameterized analytical implementation and separate development/full outputs.
3. Choose an accurate chart. Preserve absent dates as gaps. No silent interpolation, trimming, aggregation, group removal, smoothing or winsorization. Common scales for magnitude comparisons; explicitly marked free scales for within-series shape. Bars need meaningful baselines.
4. Use `assets/r_visualisation_theme.R` for new ggplot2 work when dependencies exist. Existing base-R diagnostics remain valid; do not rewrite them or install a package stack just for styling. Use explicitly named category-to-color mappings for stable meanings across samples. Font preferences require verified fallback.
5. Preserve the approved inference output, confidence level and pointwise/simultaneous interpretation. Do not fabricate intervals or use iid intervals on dependent panels for decoration. Cross-station spread is not a confidence interval. Label intervals, omitted periods and reference values correctly.
6. Preview in Positron. Export final artifacts from saved code at explicit physical dimensions: PDF or appropriate SVG, plus PNG preview. Use actual manuscript text width. Preserve input/sample/code/software provenance through the existing manifest and save captions/source notes.
7. Inspect exports at reading size for clipping, units, labels, dates, scales and non-color distinctions; compare plotted numbers to their input. State unavailable dependencies or unperformed checks. Recheck full-data outputs after expansion; passing a small test does not certify full data.

## Boundaries

- Distinguish raw/candidate prices and disclose masks and denominators.
- Source IDs are not physical sites; current brands are not historical states (D-025). Reporting gaps do not prove closures.
- Station-count shares are not sales shares or sales-weighted HHI.
- Maps need coordinate/CRS evidence; plotting cannot certify routing or merge sites.
- Model, sample, inference and material exclusion changes follow existing approval rules. Cosmetic edits do not require new scientific approval.
- No significance-driven choices or causal claims without identification.

Return saved code/output paths, interpretation, actual validation and limits. Project routing makes the skill available; do not promise that an already running client has refreshed its discovered skills.
