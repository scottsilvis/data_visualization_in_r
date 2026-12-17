# Software checks

Run the full suite from the repository root with `Rscript tests/run_tests.R`.
It checks analysis results against reference calculations, validates input
handling, and exercises the report and Git baseline workflows in temporary
folders. See the [study instructions](../instructions.md) for R package installation.

Run `Rscript tests/check_classification_evaluation.R` for focused checks of
precision–recall, calibration, and threshold evaluation. The full suite also
runs this script.
