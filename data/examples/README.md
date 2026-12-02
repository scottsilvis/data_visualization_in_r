# Synthetic example data

These CSVs are the inputs for the runnable examples in [00_run.R](../../00_run.R).
Use them to try the template or copy a layout for a new study. Put your study
inputs in `data/local/` and register their paths in `00_run.R`.

| File | Layout |
| --- | --- |
| [endpoint.csv](endpoint.csv) | One numeric endpoint per subject and a group label |
| [visits.csv](visits.csv) | One numeric outcome per subject and visit |
| [responders.csv](responders.csv) | One binary outcome per subject and a group label |
| [paired_binary.csv](paired_binary.csv) | One binary outcome per subject and visit |
| [method_comparison.csv](method_comparison.csv) | Two paired measurements per subject |
| [regression.csv](regression.csv) | A numeric outcome and predictors per subject |
| [classification.csv](classification.csv) | A binary outcome and numeric predictors per subject |

See the [data guide](../README.md) for column and row requirements.
