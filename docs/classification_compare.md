# Classification model comparison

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
    L --> M[Choose a model family if desired]
    M --> N[Tune the chosen family on all development subjects and refit]
    N --> O[Evaluate once on the holdout]
    H --> O
```

Outer scores never feed back into tuning (the path from K to G does not exist).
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
- `forest_mtry` above the number of predictors.
- No neural-network setting converging in every inner fold, or the setting to be
  used not converging on a refit. Raise `nn_maxit` or change the grid.
