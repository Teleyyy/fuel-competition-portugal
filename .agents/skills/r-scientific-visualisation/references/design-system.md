# Design System

## Design objective

A coherent visual identity across an entire thesis, article, report, or research project.

The style is professional, scientific, restrained, and distinctive rather than sterile.

## Core palette

Canonical tokens are implemented in `assets/r_visualisation_theme.R`.

| Role | Hex | Use |
|---|---:|---|
| `ink` | `#22313F` | Primary text |
| `navy` | `#17324D` | Default data series / major structural color |
| `blue` | `#0072B2` | Secondary analytical blue |
| `sky` | `#56B4E9` | Secondary/context series |
| `light_blue` | `#B9D6EA` | Context fills and bands |
| `orange` | `#E69F00` | Main focal highlight |
| `vermillion` | `#D55E00` | Strong secondary contrast / adverse state |
| `teal` | `#009E73` | Optional category |
| `purple` | `#CC79A7` | Optional category |
| `steel` | `#8293A3` | De-emphasis |
| `grid` | `#DDE4EA` | Major gridlines |
| `wash` | `#F4F7FA` | Very light fill / strip background |
| `paper` | `#FFFFFF` | Canvas |

The core categorical differentiation colors draw heavily on established color-vision-deficiency-safe colors. Brand navy/light-blue shades should not be the sole encoding for categories whose distinction must survive CVD or grayscale.

## Palette semantics

### Default analytical object
`navy`

### Comparison object
`blue` or `sky`

### Highlight / focal observation
`orange`

### Strong warning / negative contrast
`vermillion`

### Background/context
`steel`, `light_blue`, muted grey

Do not use orange and vermillion simultaneously unless two distinct contrast roles are required.

## Continuous palettes

Prefer:

- `scico` sequential palette, chosen to fit the data and light background;
- `viridis` / `cividis`;
- HCL sequential palettes.

Continuous color must vary perceptually with magnitude.

## Diverging palettes

Use a scientifically designed diverging palette with a meaningful midpoint.

Typical midpoints:
- 0 for differences and residuals;
- 1 for ratios;
- 100 for indexed values;
- a documented benchmark.

Never center a diverging scale at the median simply because it looks balanced unless the median is substantively meaningful.

## Typography

Preferred:
- Source Sans 3;
- fallback: document sans-serif / `sans`.

Single font family for figures and display tables.

Recommended report hierarchy:
- title: 14 pt, semibold/bold;
- subtitle: 10–11 pt;
- axis text: 9–10 pt;
- axis title: 9.5–10.5 pt;
- direct labels: 9–10 pt;
- caption/source: 8–8.5 pt.

For journal/paper mode, scale typography to final physical width.

## Spacing

Use generous outer margins and compact internal spacing.

Avoid:
- crowded titles;
- labels touching plot edges;
- legends squeezed into data regions;
- excessive whitespace between related panels.

## Lines and marks

Default guidance:
- main line: ~0.8–1.0 mm-equivalent ggplot linewidth;
- reference line: thinner and muted;
- CI/error bars: thinner than primary estimates;
- points: large enough to survive PDF downscaling;
- grid: subtle and subordinate.

Do not encode emphasis with arbitrary stroke thickness changes unless thickness itself has a defined meaning.

## Panel design

Default:
- white background;
- no panel border;
- horizontal major gridlines only;
- no minor grid;
- no heavy axis lines;
- left-aligned title/subtitle in report mode;
- top or bottom legend only when direct labels are not feasible.

## Annotation

Good annotations:
- explain an event;
- identify an outlier;
- state a benchmark;
- quantify a meaningful gap;
- label a turning point.

Bad annotations:
- repeat axis values everywhere;
- decorate empty space;
- editorialize beyond the evidence.

Use `ggrepel` when label collisions are plausible.

## Paper versus report mode

### `paper`
- optimized for inclusion in a thesis/article;
- white background;
- compact typography;
- title/subtitle often omitted from the panel;
- caption belongs in the manuscript;
- vector PDF/SVG primary.

### `report`
- self-contained visual;
- title/subtitle/source note within or immediately adjacent to chart;
- slightly larger typography and spacing;
- PNG + vector export.

## Multi-panel consistency

Across related panels:
- same font;
- same palette semantics;
- same date formatting;
- same number formatting;
- same CI level;
- same y-scale when level comparison matters;
- same ordering logic.

Do not change color meaning between panels.

## Accessibility

Critical distinctions need redundant encoding.

Test:
- grayscale legibility;
- deuteranopia/protanopia where feasible;
- small-size readability.

Avoid red-green contrasts as the sole differentiator.


## Preferred project look

The preferred house style is closest to:

- benchmarked dot plots for cross-sectional comparisons;
- Cleveland dots as a lighter alternative;
- ranked bars when a zero baseline is substantively meaningful;
- classic dumbbells for two-period level comparisons;
- classic slopegraphs for two-period trajectories.

Use benchmark/reference lines frequently when they add analytical context: mean, median, target, legal/regulatory threshold, pre-period level, zero, or another substantively meaningful comparator.

Do not add a benchmark merely because a chart looks empty; the comparator must answer a real analytical question.

