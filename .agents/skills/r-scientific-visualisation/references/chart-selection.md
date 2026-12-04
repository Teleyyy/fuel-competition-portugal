# Chart Selection Reference

Choose by the analytical comparison the reader needs to make.

## 1. Magnitude, ranking, and category comparison

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| Which categories are largest/smallest? | Horizontal bar | Cleveland dot / lollipop | Many categories; exact relative position matters |
| How far is each category from a benchmark? | Dot + reference line | Diverging bar / bullet chart | Target, average, zero, regulation threshold |
| How do two values compare by category? | Grouped dot | Dumbbell | Before/after, firm vs benchmark |
| What changed between two periods? | Dumbbell | Slopegraph | Few entities; direction of change is the message |
| Which drivers explain start-to-end change? | Waterfall | Contribution bars + total | Components add exactly to the bridge |
| Is concentration driven by the head? | Ranked bar | Pareto / cumulative-share curve | Market concentration, customer concentration, top-N shares |

Prefer dots over bars when zero is not substantively meaningful and precise comparison of positions matters.

## 2. Time, dynamics, and events

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| How does one measure evolve? | Line | Line + event annotations | Continuous ordered time |
| How do several series evolve? | Direct-labeled lines | Small multiples | More than 3–4 lines or overlapping trajectories |
| How do growth paths compare from different bases? | Indexed line (base=100) | Small multiples of indexed lines | Different levels make raw comparison difficult |
| How do ranks change? | Bump chart | Small multiple rank lines | Rank is the quantity of interest |
| How does composition change? | 100% stacked area/bar | Small-multiple share lines | If component trajectories matter, prefer lines |
| What happened around an intervention? | Event-study coefficient plot | Line + CI / lineribbon | Leads/lags around event time |
| What are seasonal patterns? | Line + seasonal facets | Calendar/period heatmap | Repeated periodic structure |

Do not use line charts for three unrelated annual snapshots merely because there is a date column; bars/dots may communicate discrete comparisons better.

## 3. Distribution

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| What is the shape of one distribution? | Histogram / density | ECDF / dotplot | Tail probabilities or threshold questions |
| How do groups differ? | Boxplot + raw points | Raincloud / half-eye | Shape + median/spread + observations matter |
| Many ordered distributions? | Small multiples | Ridgeline | Ordered categories/time and shape comparison |
| How much overlap is there? | Density/ECDF | Mirrored density | Two or few groups only |
| Are there extreme values? | Box/strip plot | Beeswarm | Small-to-medium n and observation-level visibility |

Avoid showing only mean ± error bars when the distribution itself is substantively relevant.

## 4. Relationship and model fit

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| Relationship between two numeric variables? | Scatter | Scatter + fitted line/CI | Model or trend is relevant |
| Dense relationship? | Hexbin / 2D density | Rasterized scatter | Thousands+ points |
| Heterogeneous relationships? | Faceted scatter | Small multiples + fitted lines | Groups have different slopes/levels |
| Relationship controlling for covariates? | Partial/marginal effect | Binned scatter + fit | Econometric communication |
| Outliers / influential cases? | Scatter with selective labels | Residual/leverage plot | Diagnostics |

A bubble chart is acceptable only when the third variable is meaningful and approximate size comparison is enough.

## 5. Composition, hierarchy, and flow

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| Part-to-whole at one point | 100% stacked bar | Waffle for very few categories | Approximate share comparison |
| Composition across groups | 100% stacked bars | Small-multiple share bars | Same denominator across groups |
| Nested hierarchy | Treemap | Sunburst only if interaction demands it | Approximate hierarchy > precise comparison |
| Two categorical dimensions | Mosaic | Heatmap of shares/counts | Cross-classification |
| Movement between states | Alluvial / Sankey | Transition matrix heatmap | Flow itself is the analytical object |

Pie/donut charts are not defaults. Use only when there are very few slices, rough composition is enough, and circular presentation is genuinely useful.

## 6. Uncertainty

| Question | Default | Expressive alternative | Use when |
|---|---|---|---|
| Many point estimates | Forest/dot-whisker | Graded intervals | Compare estimates and CIs |
| Distribution of uncertainty | Interval | Half-eye / quantile dot | Uncertainty shape matters |
| Fitted line uncertainty | Ribbon | Graded lineribbon | Multiple probability/confidence bands |
| Forecast | Line + fan/ribbon | Multiple interval bands | Forecast horizon and uncertainty both matter |

State exactly what the interval represents.

## 7. Matrices and heatmaps

Use heatmaps for:

- correlation matrices;
- cohort retention;
- category × category intensity;
- time-of-day × day-of-week patterns;
- geographic or parameter grids.

Requirements:

- meaningful row/column ordering;
- perceptually ordered continuous palette;
- centered diverging palette only if a meaningful midpoint exists;
- direct numeric labels only when cell count is small enough.

## 8. Spatial data

Use maps only when geography is part of the analytical question.

- Rates/shares -> choropleth;
- absolute counts -> proportional symbols may be more honest than choropleth;
- point events -> dot/hex density;
- change around zero -> diverging map with meaningful midpoint.

Do not let large geographic areas visually dominate when the underlying quantity is population-based without acknowledging the issue.

## 9. Tables instead of charts

Use a table when:

- exact lookup is the main task;
- the reader needs many exact values;
- values have different units and cannot share a defensible scale;
- there are only a few observations and a chart adds little;
- statistical specification detail must be reported precisely.

Consider a hybrid table with in-cell bars/sparklines only if it materially improves scanning.

## 10. "Wow" candidates that remain scientifically defensible

Use selectively:

- raincloud / half-eye;
- ridgeline;
- dumbbell;
- slopegraph;
- bump chart;
- forest / coefficient plot;
- graded interval / lineribbon;
- Pareto / cumulative-share curve;
- annotated indexed time series;
- small multiples;
- alluvial for true flows;
- mosaic for categorical composition;
- carefully ordered heatmap;
- specification curve / robustness plot.

The novelty must be subordinate to the analytical question.


## Preferred defaults for this project

When several forms are equally defensible, prefer:

- **Dot + benchmark** for category-level comparisons against a relevant reference;
- **Cleveland dot** for compact magnitude comparison;
- **Ranked horizontal bar** when zero is meaningful and ranking is central;
- **Classic dumbbell** for before/after absolute levels;
- **Classic slopegraph** for two-period trajectories.

Escalate to more expressive forms only when they reveal additional structure that the preferred defaults cannot show well.

