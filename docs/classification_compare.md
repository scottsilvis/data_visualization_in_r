# Classification model comparison

## Method card

### `classification_compare`

- **Data roles** — Map `id`, binary `outcome`, its `positive` label, complete numeric `predictors`, and optional `site` for stratification. Use one row per subject.
- **Assumptions** — Subjects are independent, folds have enough examples for each stratum, and the split design reflects the intended prediction setting. Reserve a holdout when evaluating the selected model independently.
- **Settings to change** — Use `models` and the candidate grids below to define the search. Change `outer_folds`, `inner_folds`, `holdout`, and `seed` to specify the split design. Set `metric` and `selection` before tuning, and record any `overrides`. Use `report_thresholds`, `threshold_rule`, `threshold`, and `calibration_bins` to control evaluation displays and decisions.
- **What runs and what you get** — Tune each model within inner folds and compare on shared outer folds. Optionally refit the chosen family and score the holdout. Export tuning evidence, predictions, probability metrics, and threshold results.
- **Try it** — `Rscript 00_run.R classification_compare_extended`

`classification_compare` compares ridge logistic regression, elastic-net
logistic regression, PCA followed by linear discriminant analysis (PCA + LDA),
a decision tree, a random forest, boosted trees, and a one-hidden-layer neural
network for a binary outcome. Settings and valid options are in the
`classification_compare` and `classification_compare_extended` blocks of
[00_run.R](../00_run.R). The input layout is in
[data/README.md](../data/README.md#binary-classification-model-comparison).

Run the synthetic examples with `Rscript 00_run.R classification_compare` (ridge,
elastic net, PCA + LDA) and `Rscript 00_run.R classification_compare_extended`
(ridge plus the four tree, forest, boosting, and network models). A package is
required only when its model is selected: glmnet (ridge, elastic net), MASS
(PCA + LDA), rpart, ranger, xgboost, and nnet.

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
    G --> P[Inner out-of-fold predictions of the setting used]
    P --> Q[Learn threshold if rule is max_balanced_accuracy]
    Q --> R[Confusion counts and rates on the assessment fold]
    K --> R
    K --> S[Average precision, Brier score, calibration bins]
    L --> M[Choose a model family if desired]
    M --> N[Tune the chosen family on all development subjects and refit]
    N --> O[Evaluate once on the holdout]
    N --> T[Threshold learned from development inner out-of-fold predictions only]
    T --> O
    H --> O
```

Outer scores never feed back into tuning (the path from K to G does not exist).
The same holds for thresholds: they come from the inner out-of-fold predictions (P),
never from the assessment fold or the holdout.
Scaling (glmnet, nnet) and PCA (`prcomp`) are fitted on the fitting rows of every
inner and outer split and then applied to the validation or assessment rows.
Every model returns the probability of the declared positive class, which is
checked to be finite and within [0, 1]. No model uses validation, assessment, or
holdout rows to decide when to stop fitting.

## Models, settings, and defaults

Each setting is a vector of candidate values. Omitted settings use the defaults
below. Candidates are listed from simplest to most flexible; that order is the
final tie-break.

| Model (package) | Settings and defaults | Fixed settings | Tie-break order |
|---|---|---|---|
| `ridge` (glmnet) | `ridge_lambda` (required) | | larger lambda |
| `elastic_net` (glmnet) | `elastic_net_alpha`, `elastic_net_lambda` (required) | | larger lambda, then larger alpha |
| `pca_lda` (MASS) | `pca_components` (required) | | fewer components |
| `decision_tree` (rpart) | `tree_cp` = 0.05, 0.01; `tree_maxdepth` = 2, 4 | rpart defaults for `minsplit` and `minbucket`; no internal cross-validation | larger cp, then smaller maxdepth |
| `random_forest` (ranger) | `forest_mtry` = floor(sqrt(p)) and p | `forest_trees` = 200; `threads` = 1; seed = `seed`; probability forest | smaller mtry |
| `boosted_tree` (xgboost) | `boost_max_depth` = 2, 3; `boost_nrounds` = 25, 50; `boost_learning_rate` = 0.1, 0.3 | binary logistic objective; every candidate runs exactly its rounds; no early stopping; `threads` = 1; seed = `seed` | smaller max_depth, then fewer rounds, then smaller learning rate |
| `neural_network` (nnet) | `nn_hidden_units` = 2, 4; `nn_decay` = 0.1, 0.01 | one hidden layer; logistic output; `nn_maxit` = 500; seed = `seed` | fewer hidden units, then larger decay |

Here p is the number of predictors. Trees accept `tree_cp` in (0, 1] and
`tree_maxdepth` from 1 to 30. A tree pruned to its root is a valid fit and
predicts the prevalence in its fitting rows. `forest_mtry` must be whole numbers
from 1 to p. Forests, boosting, and networks use `seed` so a rerun gives the same
results; the caller's random-number state is restored after each fit. Raise
`threads` only if exact reproducibility across thread counts is not needed.

A neural network that reaches `nn_maxit` without converging is not scored. Its
candidate has missing scores, a `failure` note in `candidate_scores`, a count in
`inner_failures` of `candidate_summary`, and no rank, so it cannot be recommended.
The comparison stops with an error if no setting converges in every inner fold,
or if the setting to be used (recommended or overridden) does not converge when
refit on an outer training set or the holdout development set.

## Selection and overrides

Choose `roc_auc` (larger is better) or `log_loss` (smaller is better). With
`best_mean` the recommended candidate has the best mean inner-fold score. With
`most_fold_wins` it has the most inner-fold wins. Each fold's winner is its
best-scoring candidate. Ties are broken by the other criterion, then by the
simpler candidate, in the order given for each model above.

An override fixes one model's setting before the analysis, with a reason. Name
the override after the model and give every parameter of that model, for example
`list(decision_tree = list(cp = 0.05, maxdepth = 2, reason = "..."))` or
`list(neural_network = list(hidden_units = 2, decay = 0.1, reason = "..."))`.
Each value must be in the model's grid. An override applies to every outer split
and to the holdout refit. The exports keep the automatic recommendation, the
setting used (`used_<parameter>` columns), and the reason side by side.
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
| Holdout metrics (`holdout_metrics`, `holdout_thresholds`) | Holdout subjects | No | No |

## Precision-recall and calibration

Every outer fold and the holdout report five probability measures: ROC AUC, log
loss, average precision, positive-class prevalence, and the Brier score (mean
squared difference between the probability and the 0/1 outcome).

- **Average precision (AP)** is the step-wise area under the precision-recall
  curve: the sum, over distinct scores from high to low, of the gain in recall
  times the precision at that score, calling a subject positive when its score is
  at least that value. Subjects with the same score enter together, so AP does not
  depend on the order of ties. AP is missing when there are no positive subjects.
  A no-skill model has AP near the prevalence.
- `outer_scores` has the fold-level values. `probability_metrics` has, per model and
  measure, the mean, SD, minimum, and maximum of the fold values
  (`mean_of_fold_scores`, ...) and, in a separate column, `pooled_out_of_fold`: the
  measure computed once on all out-of-fold predictions together. The two differ
  because the pooled value weights subjects, not folds, and mixes models fitted on
  different training sets.
- Calibration uses `calibration_bins` equal-width bins on [0, 1] (default 10;
  [lower, upper), with 1 in the last bin). `outer_calibration_bins` pools the outer
  assessment predictions per model; `holdout_calibration_bins` covers the holdout.
- Figures: `precision_recall.png` and `calibration.png` (pooled outer assessment,
  model-comparison evidence) and `holdout_precision_recall.png` and
  `holdout_calibration.png` (the chosen model on the holdout). The precision-recall
  plot has a dashed prevalence baseline; calibration points are labeled with bin counts.

Model ranking, selection, and the paired differences still use `metric`
(`roc_auc` or `log_loss`) only.

## Decision thresholds

Set `report_thresholds = TRUE` to report confusion counts at a probability
threshold. A subject is called positive when its probability is greater than or
equal to the threshold, so a probability exactly equal to the threshold is
positive. Choose one rule with `threshold_rule`:

- `"fixed"` (default) uses `threshold`, a probability from 0 to 1 (`NULL` means 0.5).
- `"max_balanced_accuracy"` ignores `threshold` and learns it for each model inside
  each outer split. Candidates are the distinct inner out-of-fold probabilities of
  the setting used in that outer training set (each subject predicted by a fit that
  left its inner fold out). The candidate with the highest balanced accuracy wins.
  Ties (within 1e-12) go to the candidate closest to 0.5, then to the smaller one.
  For the holdout, the threshold is learned the same way from the inner
  out-of-fold predictions of the final tuning pass on development subjects. Outer
  assessment and holdout subjects never take part. The final model is refit on
  more subjects than the inner fits, so the threshold is an estimate, not exact.

`outer_thresholds` and `holdout_thresholds` give, per row, the rule, threshold,
the data used to choose it (`threshold_data`, `n_threshold_data`,
`n_threshold_positive`, and the balanced accuracy on those data), TP, FP, TN, FN,
sensitivity, specificity, precision, and balanced accuracy. A rate with a zero
denominator is empty (missing), and balanced accuracy is missing if either of its
rates is. `outer_threshold_summary` gives the mean and SD of the fold values
(skipping missing folds and counting them in `n_folds_defined`) beside
`pooled_out_of_fold` values from the summed counts. Changing only a fixed
threshold changes these counts and nothing else in the run.

## Outputs

Written to `results_*/classification_compare/` (the run folder is ignored by Git):
`outer_folds`, `inner_folds`, `candidate_scores`, `candidate_summary`,
`selected_settings`, `outer_predictions`, `outer_scores`, `probability_metrics`,
`outer_calibration_bins`, `model_comparison`, `paired_differences`, `metric_data`,
`outer_thresholds` and `outer_threshold_summary` when `report_thresholds` is on,
`holdout_*` when `holdout` is set (including `holdout_thresholds` and
`holdout_calibration_bins`), `figure.png` with the paired outer-fold scores, and
`precision_recall.png`, `calibration.png`, and their `holdout_` versions. Subject-level tables are linked
in `report.html` rather than printed. The methods draft is in `methods.md`.

## Errors to expect

- Duplicate or missing subject IDs.
- Infeasible folds. Each stratum needs enough subjects for every outer fold and
  for every inner fold in the training set. The message names the strata.
- PCA components above the number of predictors or the rank of the fitting rows.
- `forest_mtry` above the number of predictors.
- No neural-network setting converging in every inner fold, or the setting to be
  used not converging on a refit. Raise `nn_maxit` or change the grid.
