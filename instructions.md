# Study template instructions

Once this repository is marked as a GitHub template, use **Use this template**
to start a separate repository for each study. Keep the study repository private
under the approved owner. Edit [00_run.R](00_run.R) to declare the datasets,
column roles, methods, contrasts, and outputs. The public template contains
synthetic examples, not study data.

## Study setup and implementation freeze

A repository created from a template has its own history. It does not sync
with this repository. Bring in reviewed updates deliberately before analysis
begins, and make study-specific changes in the private study repository.

On the first analysis run from the study checkout, the runner tags the study repository's
current commit as `study-analysis-start`. This is the study commit, including
any committed setup changes. Commit the code you want to preserve before that
run. Later runs record the same baseline alongside their current commit,
working-tree status, and executed `00_run.R`. A synthetic run in the study
checkout also counts, so use a separate checkout to try the examples first.

To share the baseline with collaborators or preserve it across clones, push
the tag to the private study repository with `git push origin study-analysis-start`.
The runner creates the tag locally. It does not sync or push to GitHub.

## Quick start

Open [Study.Rproj](Study.Rproj) in RStudio to start at the repository root.
The project uses UTF-8 and starts with a fresh R workspace.

In the RStudio **Console**, install the packages for the full synthetic study.
The runner checks packages for the analyses you select.

```r
install.packages(c(
  "readr", "emmeans", "nlme", "ggplot2", "htmltools", "base64enc", "ragg",
  "glmnet", "lpSolve", "MASS", "rpart", "ranger", "xgboost", "nnet"
))
```

Then run all examples or select an analysis by name from the RStudio
**Terminal** tab or a terminal at the repository root.

```sh
Rscript 00_run.R
Rscript 00_run.R visits
Rscript 00_run.R ridge
Rscript 00_run.R classification_compare
```

Pass analysis names to run only those analyses. When adapting the template,
update the inline dataset options to match your registered dataset names.
See [data layouts](data/README.md) and the [Choose an analysis guide](docs/README.md#start-with-your-study-question).

## Prepared numeric endpoint: one-command report

First try the bundled example in a **disposable clone**, not your study
checkout. The first run creates a local baseline tag.

```sh
Rscript --vanilla 00_run.R endpoint_kruskal
```

The example uses `data/examples/endpoint.csv`. For a new study, keep the approved,
prepared numeric outcome table outside Git (for example, in the ignored
`data/local/` folder). Give the input a name in `study$datasets`, then add one
named entry to `study$analyses` with that dataset and explicit column roles.
Choose the method for the study design rather than copying the example by default:
`endpoint_kruskal` demonstrates Kruskal–Wallis and Dunn comparisons for independent
observations. It is not a workflow for paired or repeated observations. The
runner does not convert instrument exports or calculate the outcome from raw
measurements.

After reviewing and committing the configuration, run
`Rscript --vanilla 00_run.R <analysis_name>`. Check the named output folder for
the CSV tables and figure, and the run folder for `report.html`, `methods.md`,
and `run-record.txt`. Keep these with the study in approved storage. Review the
report and assumptions before using the results.

## Review the outputs

Each invocation writes to `results_YYYY-MM-DD_HH-MM-SS/` using the configured
timezone. Open `report.html` for the methods, results, embedded figures, residual
plots, and any analysis failures. The folder also contains the editable
`methods.md`, CSVs, figure files, the executed `00_run.R`, resolved
`settings.R`, and `run-record.txt`. The run record includes input fingerprints,
Git status, and package versions. Keep study inputs under `data/local/` and
archive the run folders you use. Both locations are ignored by Git.

If an analysis fails, the report identifies it and retains other completed
analyses. The command exits with an error after writing the report.

Run the software checks with `Rscript tests/run_tests.R`. See the [test guide](tests/README.md).

## Script conventions

Prefer straightforward R code and descriptive names, even when a shorter
expression would save a little work. Start each script with its purpose,
expected inputs, and outputs. Separate longer scripts into named sections.
At function boundaries, document expected types and shapes, such as one
column name, an ordered character vector, or a data frame with one row per
subject. Use comments to explain choices that affect the analysis.

In `00_run.R`, keep settings comments focused on what to tune, valid options,
and defaults. Keep dataset choices beside the settings and keep one method list at the top of the analysis section. Document
row layouts and input examples in [data/README.md](data/README.md).
