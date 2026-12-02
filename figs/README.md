# Standalone figures

This folder is the default destination for the standalone plotting helper in
[r/00_setup.R](../r/00_setup.R). By default, `save_fig()` writes to
`figs/final/`. Git ignores files there except those named `example_*`.

Figures from the study runner live in the corresponding analysis subfolder
under `results_<timestamp>/`, alongside the study report and tables. See the
[study instructions](../instructions.md) for the run workflow.
