# Classification model comparison

`classification_compare` compares ridge logistic regression, elastic-net
logistic regression, and PCA followed by linear discriminant analysis (PCA + LDA)
for a binary outcome. Settings and valid options are in the
`classification_compare` block of [00_run.R](../00_run.R). The input layout is in
[data/README.md](../data/README.md#binary-classification-model-comparison).

Run the synthetic example with `Rscript 00_run.R classification_compare`.

## Design

Nested, stratified cross-validation separates two jobs.

- **Inner tuning** picks each model's settings. It uses only the inner
  validation folds inside an outer training set.
- **Outer assessment** scores the refit model on subjects that tuning never saw.
  Every model is assessed on the same outer subjects.

```mermaid
flowchart TD
    A[One row per subject, unique IDs] --> B[Set aside holdout if holdout > 0]
    B --> H[Holdout subjects]
    B --> C[Development subjects]
    C --> D[Outer folds stratified by outcome or site and outcome]
    D --> E[Outer training set and outer assessment fold]
    E --> F[Inner folds inside the training set, shared by all models]
    F --> G[Score each candidate on inner validation folds]
    G --> I[Recommend a setting; apply a predeclared override if any]
    I --> J[Refit on the full outer training set]
    J --> K[Predict the outer assessment fold]
    K --> L[Outer scores and model comparison]
    L --> M[Choose a model family if desired]
    M --> N[Tune the chosen family on all development subjects and refit]
    N --> O[Evaluate once on the holdout]
    H --> O
```

Outer scores never feed back into tuning (the path from K to G does not exist).
Scaling (glmnet) and PCA (`prcomp`) are fitted on the fitting rows of every inner
and outer split and then applied to the validation or assessment rows.

## Selection and overrides

Choose `roc_auc` (larger is better) or `log_loss` (smaller is better). With
`best_mean` the recommended candidate has the best mean inner-fold score. With
`most_fold_wins` it has the most inner-fold wins. Each fold's winner is its
best-scoring candidate. Ties are broken by the other criterion, then by the
simpler candidate: larger lambda, then larger alpha, then fewer components.

An override fixes one model's setting before the analysis, with a reason. It
applies to every outer split and to the holdout refit. The exports keep the
automatic recommendation, the setting used, and the reason side by side.
Candidate scores are unaffected by an override.

## Reading the evidence

Outer assessment scores are model-comparison evidence. If you choose a model
family from them, the winning outer score is optimistic and is not an
independent evaluation of the chosen model. Set `holdout` above zero for an
evaluation that stays out of tuning and family selection. The family with the
best mean outer score is tuned on all development subjects, refit, and scored
once on the holdout. The run exports `holdout_tuning_folds` and
`holdout_candidate_scores` for this final tuning pass on development subjects.
The `holdout_metrics` table records the override reason when one applies.

| Table | Rows used | Used for tuning | Used to compare families |
|---|---|---|---|
| Inner scores (`candidate_scores`, `candidate_summary`) | Inner validation folds | Yes | No |
| Outer scores (`outer_scores`, `model_comparison`) | Outer assessment folds | No | Yes |
| Holdout metrics (`holdout_metrics`) | Holdout subjects | No | No |

## Outputs

Written to `results_*/classification_compare/` (the run folder is ignored by Git):
`outer_folds`, `inner_folds`, `candidate_scores`, `candidate_summary`,
`selected_settings`, `outer_predictions`, `outer_scores`, `model_comparison`,
`paired_differences`, `metric_data`, `holdout_*` when `holdout` is set, and
`figure.png` with the paired outer-fold scores. Subject-level tables are linked
in `report.html` rather than printed. The methods draft is in `methods.md`.

## Errors to expect

- Duplicate or missing subject IDs.
- Infeasible folds. Each stratum needs enough subjects for every outer fold and
  for every inner fold in the training set. The message names the strata.
- PCA components above the number of predictors or the rank of the fitting rows.
