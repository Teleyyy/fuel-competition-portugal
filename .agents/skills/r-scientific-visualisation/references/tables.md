# Table System

Tables and figures must look like one publication family.

## Package choice

Use:
- `tinytable` for multi-format outputs, especially LaTeX/PDF/Typst;
- `gt` for rich HTML/Word/report output;
- `modelsummary` for regression/model tables, typically rendered through a compatible table backend;
- `gtsummary` when its statistical summaries fit the task.

Do not lock the entire project to a package that cannot reproduce the required final format.

## Table design

### Structure

- no vertical rules;
- minimal horizontal rules;
- strong top/header separation;
- light row guides only for dense tables;
- sensible row groups/spanners;
- short, explicit column headings;
- units in column headings where possible.

### Alignment

- text: left;
- integer/count columns: right;
- decimals: right, with consistent precision;
- percentages: consistent number of decimals;
- p-values: consistent formatting, e.g. `<0.001`;
- signs and parentheses should align cleanly.

### Numeric formatting

Define project-wide helpers for:
- percentages;
- currency;
- large numbers (`k`, `m`, `bn` only when appropriate);
- decimal places;
- negative values;
- confidence intervals.

Do not mix `12.4%`, `12.40 %`, and `.124` in the same document unless they represent different quantities.

### Color

Paper mode:
- mostly monochrome;
- navy/ink header hierarchy;
- orange only for an analytically important highlight;
- very light blue wash for optional group/spanner emphasis.

Report mode:
- may use a navy header or a light-blue header band;
- maintain high contrast and avoid large saturated fills.

Conditional color is allowed only when it helps interpretation.

### Regression tables

Prefer:
- coefficient;
- standard error or CI;
- N;
- fixed-effects indicators;
- model fit metrics actually useful to the reader;
- clear dependent-variable labels;
- informative model names.

Significance stars are not the primary visual encoding and should not replace confidence intervals or substantive interpretation.

Avoid:
- excessive decimal precision;
- raw variable names;
- unexplained abbreviations;
- dozens of controls printed when a grouped "Controls: Yes" row is more useful.

### Source and notes

Use a consistent muted style for:
- source;
- sample definition;
- standard-error clustering;
- significance notation;
- transformations;
- exclusions.

The note should tell the reader what they need to interpret the table, not reproduce the methods section.
