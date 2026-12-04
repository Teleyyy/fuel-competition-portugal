# Econometric and Scientific Figure Patterns

## Coefficient / forest plot

Use instead of or alongside a regression table when comparison of effect sizes is the task.

Required:
- estimates as points;
- intervals from the approved inference output, with level/method labels;
- null reference: zero for additive effects, one for ratios;
- meaningful ordering;
- human-readable labels;
- units or scale interpretation;
- model/specification grouping if multiple models are shown.

If models are not directly comparable, do not place them on one common visual scale without explaining why.

## Event study

Required:
- event time on x;
- estimates on y;
- CI;
- horizontal zero reference;
- vertical event-time reference;
- omitted/reference period clearly indicated;
- pre-period and post-period visually legible;
- exact clustering/inference method documented in caption/note.

Do not connect coefficients with a line if the line could imply interpolation that is not substantively intended. If connecting them improves temporal reading, points must remain visible.

## Difference-in-differences descriptive trends

Show:
- treated and control trends before and after;
- intervention marker;
- same units and scale;
- enough pre-period observations to assess trend shape.

Do not claim parallel trends from visual similarity alone.

## Marginal effects / predicted values

Prefer predicted outcome/effect with intervals over raw interaction coefficients when the substantive question concerns conditional effects.

Use:
- focal covariate on x;
- prediction/effect on y;
- one or few moderators;
- direct labels or small multiples;
- CI ribbon/interval.

## Binned scatter

Useful for visually summarizing conditional relationships, but document:
- residualization/control method;
- bin construction;
- fitted line specification;
- weights if any.

Do not present a binned scatter as raw data if controls were partialled out.

## Distributional treatment effects

Consider:
- ECDFs;
- quantile-effect plots;
- rainclouds/half-eyes;
- distributional regression visualizations.

Mean charts may answer mean questions; use distributions when the question concerns distributional structure.

## Robustness / specification

When many specifications exist, consider:
- coefficient-by-specification plot;
- specification curve;
- small multiples grouped by model choice;
- coefficient plot with robustness bands.

A robustness visual should expose specification choices, not conceal them.

## Forecasting

Show:
- historical observations;
- point forecast;
- forecast horizon;
- prediction intervals, ideally 80% and 95% when appropriate;
- clear visual distinction between observed and forecast periods.

Prediction intervals must widen only according to the model/output, not an aesthetic assumption.

## Residual / diagnostics

Use diagnostic plots when model validity is the question:
- residual vs fitted;
- Q-Q;
- leverage/influence;
- autocorrelation;
- residual time series.

Diagnostics need not follow the report's storytelling style as tightly, but should still use the same font and basic palette.

## Market structure / competition economics

Useful patterns:

### Market shares
- ranked horizontal bar;
- dumbbell for pre/post transaction;
- cumulative-share/Pareto curve for concentration;
- 100% stacked bar only when composition is the point.

### Price/output evolution
- indexed line;
- line with intervention/event bands;
- small multiples by product/market;
- confidence bands for modeled counterfactuals.

### HHI / concentration
- dot/bar against thresholds if thresholds are substantively relevant;
- pre/post dumbbell;
- decomposition bars where additive contribution is meaningful.

### Diversion / substitution
- heatmap/matrix with ordered products;
- network only when network topology itself matters;
- avoid unreadable chord diagrams unless flow structure is central.

### Geographic markets
- map only when geography is analytically relevant;
- pair maps with ranked bars or distributions when precise comparison matters.

## Statistical annotation

Prefer:
- effect size;
- interval;
- sample size;
- benchmark.

Do not plaster significance stars over a chart unless the scientific convention specifically requires them.
