# Project integration

Execute from repository root. Read docs/DECISIONS.md and docs/OPEN_QUESTIONS.md for scientific authority and docs/CROSS_CHAT_COORDINATION.md for coordination.

research-data-governance owns input integrity; station-identity-and-labeling owns identities and labels; spatial-competition-measurement owns geometry/routing; applied-econometrics owns approved estimation/inference; econometric-audit reviews evidence. This skill owns visual presentation and export QA.

Current input is selected by analysis/ACTIVE_DATASET.json. Under working_v1, use outputs/working_v1/dev_2025/daily_prices.csv (365 dates x four fuels) and R/06_review_working_data.R. D-029 approves the named price treatments; price_analysis is the default. Counts are research-location proxies, not source IDs or certified physical stations. R/05 and outputs/revision_2025 are historical; preserve them. Row-level data are optional. 2025 remains a development window.

For later ggplot work, map colors explicitly by FuelId, state weighting, and distinguish reporting-location counts from nonmissing analysis-price counts. Use free scales only for within-panel shapes, common scales for level comparison. Preserve absent dates rather than drawing across gaps.

Descriptive daily averages do not automatically need uncertainty bands. Model intervals must use the specified covariance and method, not an automatic 1.96 multiplier. Zero is the null for additive effects, one for ratios. Do not draw a synthetic zero-width CI for an omitted reference period. Record sample/input parameters and validate again after expanding to full data.
