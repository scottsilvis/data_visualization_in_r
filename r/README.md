# R implementation

[00_run.R](../00_run.R) is the study entry point. Edit it to choose datasets,
methods, and settings for a study. The scripts here implement those choices.

| Files | Purpose |
| --- | --- |
| [run_study.R](run_study.R), [study_report.R](study_report.R) | Run selected analyses and export figures, tables, methods prose, run records, and the HTML report |
| [study_analysis.R](study_analysis.R), [common_helpers.R](common_helpers.R) | Dispatch methods and provide shared validation and plotting code |
| Analysis scripts | Implement independent, paired, categorical, correlation, regression, and classification workflows |
| [00_setup.R](00_setup.R), [01_load_data.R](01_load_data.R) | Provide setup, CSV loading, and figure export for standalone scripts |

Use the [analysis guide](../docs/README.md) to choose a method and the
[software checks](../tests/README.md) to verify changes to an implementation.
