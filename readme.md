# [Study title]

[Author names]

---

This repository contains the analysis code for [study or manuscript title].
The analyses evaluate [primary research question] in [study population or
experimental system].

## Project Overview

- **Objective** — [State the primary question or hypothesis.]
- **Study design** — [Describe the experimental unit, groups, and measurement schedule.]
- **Outcomes** — [Name the primary outcome and any secondary outcomes.]
- **Planned analyses** — [Summarize the statistical comparisons or prediction tasks and the outputs they support.]

## Repository Structure

```text
.
├── 00_run.R         Study datasets, methods, and analysis settings
├── Study.Rproj      RStudio project
├── data/            Input layouts and synthetic example datasets
├── r/               Analysis methods and report generation
├── docs/            Method guides and workflow diagrams
├── tests/           Automated software checks
├── test/            Standalone example data generator
└── figs/            Standalone figure output
```

## Data

[Describe the datasets used by the configured analyses. For each dataset,
give its source, explain what one row represents, and note any access
restrictions or preprocessing.]

| Dataset | Unit of observation | Key variables | Used in |
| --- | --- | --- | --- |
| [Dataset name or path] | [Subject, subject and visit, or other unit] | [ID, groups, outcomes, and covariates] | [Analysis name in `00_run.R`] |

The template includes [synthetic example datasets](data/examples/README.md).
See the [data guide](data/README.md) for input layouts. Private study inputs
can live in the Git-ignored `data/local/` folder.

## Analysis Workflow

### 1. [Primary analysis]

[Describe which dataset is used, which groups or measurements are compared,
and what the analysis estimates. Name the table or figure it produces.]

### 2. [Secondary analysis]

[Describe any follow-up comparison, repeated-measures analysis, or model
evaluation. Add sections for the remaining analyses in this study.]

The [analysis guide](docs/README.md) maps study questions to methods and
explains the assumptions, settings, and outputs for each workflow.

## Setup and Execution

1. Open [Study.Rproj](Study.Rproj) in RStudio and install the packages listed
   in the [setup instructions](instructions.md#quick-start).
2. Configure the study datasets and named analyses in [00_run.R](00_run.R).
   Commit the intended study code before running it for the first time so
   the runner can record that commit as the study baseline.
3. From the **Terminal** at the repository root, run the configured study.

   ```sh
   Rscript 00_run.R
   ```

   To run one analysis, pass its name as an argument.
4. Open `report.html` in the new `results_<timestamp>/` folder. The same folder
   contains the CSV tables, figures, editable methods draft, and run record.

See the [full instructions](instructions.md) for trying the examples,
managing the study baseline, and running the software checks.
