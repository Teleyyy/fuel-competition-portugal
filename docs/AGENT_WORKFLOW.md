# How the tools worked together

```mermaid
flowchart LR
    S[Source files and provenance] --> P[Python and SQL preparation]
    P --> D[Frozen panels and spatial features]
    D --> R[R estimation in Positron or Rscript]
    D --> Q[PyQGIS layouts and map exports]
    R --> V[Tables, figures and diagnostics]
    Q --> V
    V --> L[LaTeX, bibliography and final PDF]
    A[Owner decisions and shared handoff] --- P
    A --- R
    A --- L
```

| Participant or tool | Role |
| --- | --- |
| Research owner | Approves scientific choices and evidence rules. Reviews interpretation and decides what belongs in the paper. |
| Codex | Data preparation, spatial and QGIS work, output review, manuscript editing and Windows build. Saved code and handoffs allow another agent to continue. |
| Claude Code | Executes and reviews bounded research work, audits assumptions and prepares handoffs. Some historical runs used a Linux VM with different installed packages. |
| Positron and R | Run registered R models and lightweight execution checks. Return saved coefficients, diagnostics and figures for interpretation. Rscript can run supported tasks directly. |
| Python, DuckDB and OSRM | Build and join panels, check lineage and construct or validate spatial exposure. OSRM was run locally for the travel-time extension. |
| QGIS and LaTeX | Map-source composition, reusable layouts, figure export, scientific typesetting, bibliographic build and PDF inspection. |

## Reusable routine for a new project

1. Establish one dataset pointer, a data dictionary and a decision register. Fix keys, time coverage and source ownership before modelling.
2. Record one agent's scope, files to touch and expected outputs in the shared coordination note. Inspect existing outputs before rerunning anything.
3. Freeze the specification and inputs for a computational handoff. State which changes need author approval, how to check the output, and where to save it.
4. Save the executed script, environment record, input and output hashes and the checks that ran. Keep failed attempts and unresolved issues clearly distinguished from accepted results.
5. Link reviewed tables and figures in the manuscript. Build and inspect the resulting pages. Store substantive decisions in the decision register and operational details in the handoff.

## Handoff template

    Task ID and owner:
    Purpose and approved decision IDs:
    Input snapshot, keys and expected hashes:
    Commands and tool versions:
    Files owned and output paths:
    Checks passed, failed or not run:
    Interpretation limits:
    Open questions and next action:

In the original archive the operational notebook is `docs/CROSS_CHAT_COORDINATION.md`. Use [project instructions](../AGENTS.md) when reusing the pattern in this starter.
