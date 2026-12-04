# Reusing the workspace

These folders separate runnable examples, methods that expect research inputs, and historical reference material.

| Directory | Role |
| --- | --- |
| `examples/` and `tests/` | Standalone examples and checks on generated observations |
| `R/` and `python/` | Selected empirical methods and spatial workflows |
| `research_v2/revisions/d088_20261126/` | Selected execution code and designs for one documented analytical release |
| `reference/` | Historical code with machine-specific paths replaced by placeholders |
| `.agents/skills/` | Procedures for provenance, station identity, spatial measurement, econometrics, visualisation and review |

## Toolchain

- **Python and SQL.** The project used Python 3.11 and DuckDB 1.4.3. [Pair-builder dependencies](../requirements-static-euclidean.txt) describe the small environment for the static straight-line pair builder. The example uses the Python standard library.
- **R and Positron.** The verification setup used R 4.4.1, arrow 23.0.1.2, data.table 1.17.8, fixest 0.13.2, jsonlite 1.8.9 and digest 0.6.37. The synthetic checks use base R.
- **QGIS and OSRM.** The archived methods include map builders and routing scripts. Use a matching PyQGIS installation for geospatial work. The original routing ran locally with OSRM 26.10.0. Point the scripts to your own layers and document the extract, projection, speeds and route direction.
- **LaTeX.** The original workflow assembled validated output into a separate manuscript, which was built with XeLaTeX and Biber. Keep figures, bibliography and model logs linked from your own document.

## Reproduce the workflow with new data

Load authorised inputs and document their units, coverage and identifier semantics. Build a stable site key, define the price outcome and make the exposure measures on a common sample. Keep separate manifests for the measurement and estimation stages.

Start with the three synthetic commands in the [README](../README.md). The [registered estimator wrapper](../research_v2/tools/REPRODUCE_D088.md) shows how a frozen model, input frame and stored estimates can be checked together. It requires the referenced model frames and manifests. Historical method files may point to other research scripts, release directories and tools. Use the [agent workflow](AGENT_WORKFLOW.md) to record any adaptation and its checks.
