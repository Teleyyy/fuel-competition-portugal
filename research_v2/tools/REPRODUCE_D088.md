# Repository-only reproduction of D-088 models

Requirements: installed R with arrow, data.table, fixest, jsonlite and digest. No package installation or network request is performed. Paths are resolved from this tool, not the shell working directory. `--root` and `--version` may explicitly select another local checkout/release.

From any working directory, run Rscript with the full path to `reproduce_d088.R`. Examples (shown relative to repository root):

```
Rscript research_v2/tools/reproduce_d088.R --suite primary --model-id 3201__euclidean__basic__raw__circle__2__S5
Rscript research_v2/tools/reproduce_d088.R --suite coarse --model-id 3201__euclidean__S5
```

The primary suite accepts any registered primary model ID; the coarse suite accepts any of the twelve seven-band models. `--output` selects a NEW result directory; existing directories are refused. Defaults write timestamped checks under `research_v2/diagnostics/reproduction_checks`.

The tool uses the published model frames, exactly the registered formula, municipality clustering and original finite-sample adjustment. It checks the sample key, N, every fitted coefficient and the covariance against saved results, then writes a manifest and the newly reproduced values. It does not change source data, release results, specifications or multiplicity families. Historical full-run scripts remain separately preserved; this is a portable registered-model verification entry point, not a replacement claim that all original data intake/routing can run without their documented raw inputs.

The global `analysis/ACTIVE_DATASET.json` continues to describe the historical working_v2 parent. Current thesis reproduction deliberately selects `research_v2/revisions/d088_20261126`. This distinction prevents accidentally restoring the unmasked 2024 episode.
