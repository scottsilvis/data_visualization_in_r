# Linear and logistic regression

## Method cards

### `linear_regression`

- **Data roles** — Map `id`, numeric `outcome`, `predictor`, and optional `covariates`. Declare categorical predictors in `categorical_levels`.
- **Assumptions** — Subjects are independent and the conditional mean is modeled correctly. Standard inference assumes constant residual variance and approximately normal residuals.
- **Settings to change** — Choose covariates based on the study question. Put the intended reference first in each categorical level list. Set `confidence` for the coefficient intervals and `annotate` for the figure caption.
- **What runs and what you get** — Account for incomplete rows, fit the model, and report coefficients, model fit, and residuals versus fitted values.
- **Try it** — `Rscript 00_run.R regression_linear`

### `logistic_regression`

- **Data roles** — Map `id`, binary `outcome`, explicit `event` and `non_event`, `predictor`, and optional `covariates`. Declare categorical levels and references.
- **Assumptions** — Subjects are independent and numeric effects are modeled as linear on the log-odds scale. The design must have full rank and overlap sufficient for finite maximum-likelihood estimates.
- **Settings to change** — Set the event and reference levels to establish odds-ratio direction. Choose adjustment variables before fitting, set `confidence` for Wald intervals, and use `annotate` for the caption.
- **What runs and what you get** — Check complete cases, rank, and separation. Fit the model and export log-odds coefficients and adjusted odds ratios with Wald intervals.
- **Try it** — `Rscript 00_run.R classification_logistic`

Use `linear_regression` for a numeric outcome and `logistic_regression` for a binary
outcome, with one primary predictor and optional adjustment covariates (layout in
[data layouts](../data/README.md); examples: the regression and classification CSVs).
These workflows estimate associations; they do not establish causation.

- `predictor`: one column. `covariates`: more columns, or `NULL`.
- `categorical_levels`: a named list such as `list(treatment = c("Control", "Low",
  "High"))`. Listed columns are categorical, use treatment coding, and the **first
  level is the reference**. Reversing the order changes the coefficient labels and
  contrasts but not the fit. Every other model column must be numeric.
- Complete cases: subjects missing the outcome, predictor, or any covariate are
  excluded and listed. `missing_values` counts missing cells per variable.
- Rank deficiency (a duplicated or perfectly collinear term, a constant column, or
  a level explained by other variables) stops with a message naming the aliased terms.
- `confidence`: proportion, default 0.95. `annotate`: `TRUE` (default) or `FALSE`.
- Linear: `stats::lm()`; t-based intervals, t statistics and p-values, n, R-squared,
  and a residuals-versus-fitted figure. Check linearity, equal spread, and
  residual shape in that plot.
- Logistic: `stats::glm(family = binomial)`. `event` and `non_event` label the two
  outcomes. Coefficients are on the log-odds scale; odds ratios are their
  exponentials with **Wald** intervals and Wald z p-values (approximate with few events).
  The analysis sample table shows complete subjects, events and non-events.
- Separation: the workflow first checks for complete or quasi-complete separation
  with a linear program (Konis, 2007) and stops with an explanation if found, then
  also stops on non-convergence or glm warnings. A reliable check needs a solver, so
  this workflow, and only this one, requires the **lpSolve** package
  (`install.packages("lpSolve")`). Packages that fit penalized models were not used
  because the template reports ordinary maximum-likelihood results.

```mermaid
flowchart LR
    A[One row per subject] --> B[Declare predictor, covariates, reference levels]
    B --> C[Exclude incomplete cases and count them]
    C --> D{Rank-deficient?}
    D -->|yes| E[Stop and name aliased terms]
    D -->|no| F{Method}
    F -->|linear| G[lm, t-based intervals, residual plot]
    F -->|logistic| H{Separation?}
    H -->|yes| I[Stop with explanation]
    H -->|no| J[glm, log-odds and Wald odds ratios]
    G --> K[Tables, CSV and report]
    J --> K
```
