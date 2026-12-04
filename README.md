# Fuel Competition Research Workspace

A research workflow for studying retail prices across locations. It grew out of an applied economics project on fuel stations in mainland Portugal. This repository brings together the methods and practical handoff procedures used to connect data preparation, spatial analysis, estimation and manuscript production.

| Start here | What you will find |
| --- | --- |
| [Project history](docs/RESEARCH_HISTORY.md) | How the research moved from geographic rivalry measures to price dynamics, prediction and verification |
| [Agent workflow](docs/AGENT_WORKFLOW.md) | How the research owner, Codex, Claude Code, Positron and QGIS shared tasks, files and checks |
| [Reuse the workspace](docs/REPRODUCTION.md) | Toolchain, directory map and steps for setting up another study |
| [Data access and attribution](docs/DATA_ACCESS.md) | Input categories, public source pages and the data boundary |
| [File origins](docs/FILE_ORIGINS.csv) | Provenance and exact file hashes for the exported methods and procedures |

## Try it with synthetic data

From the repository root, with Python 3 and R installed:

    python examples/rival_sets.py
    Rscript tests/test_erse_within_synthetic.R
    Rscript tests/test_erse_calendar_hac.R

The Python example compares cumulative counts and disjoint bands for the same fictional stations. A river crossing and one-way access change the road-based counts. The R checks verify within-estimator arithmetic and a calendar-aware covariance helper with generated observations.

## Use it for your own research

1. Set up separate read-only inputs, an analytical snapshot and output directories. Write down what makes a row unique, how IDs change and whether timestamps record an event or its reporting.
2. Define comparison groups and freeze specifications before estimation. Use the same evaluation records when comparing predictive models.
3. Save the executed script, its input and output hashes and the checks that ran. Keep the decision register and agent handoff alongside the code.

R code covers rival counts, price changes, panel models and spatial validation. Python and JavaScript cover data preparation, mapping and route construction. The research procedures under `.agents/skills/` provide templates and validation rules. The `reference/` tree gives historical implementations with workstation paths replaced by placeholders.

This repository contains the research environment and synthetic examples. The datasets, empirical result files, generated maps and thesis are outside the public release.
