# Analysis guide

## One-way ANOVA and Tukey

Use `one_way_anova` for a numeric endpoint measured once per independent
subject, with a categorical group. Declare group order and confidence level.
Use `annotate` to choose a contrast from the results or set it to `NULL`.
The report includes all Tukey comparisons, including adjusted p-values,
simultaneous confidence intervals, and contrast direction. Assess residual
behavior and equal variance in the context of the study design.

```mermaid
flowchart LR
    A[One endpoint per subject] --> B[Validate groups and outcomes]
    B --> C[Fit one-way ANOVA]
    C --> D[Omnibus table and residuals]
    C --> E[All Tukey comparisons]
    E --> F[Selected figure annotation]
    E --> G[Full report and CSV]
```

## Kruskal–Wallis and Dunn

Use `kruskal_dunn` for a rank-based comparison of independent groups. See the
[method guide](kruskal_dunn.md).

## Wilcoxon rank-sum

Use `wilcoxon_rank_sum` for two chosen independent groups. See the
[method guide](wilcoxon_rank_sum.md).

## Paired visits

Use `paired_t_test` or `wilcoxon_signed_rank` for two visits in one group. See the
[method guide](paired_visits.md).

## Welch t-test and Welch ANOVA

Use `welch_t_test` for two groups or `welch_anova` (omnibus only) for three or
more when variances may differ. See the [method guide](welch_tests.md).

## Fisher exact test

Use `fisher_exact` for a binary outcome in two groups. See the
[method guide](fisher_exact.md).

## Exact McNemar test

Use `mcnemar_exact` for a binary outcome at two visits. See the
[method guide](mcnemar_exact.md).

## Spearman correlation

Use `spearman_correlation` for two numeric measurements per subject. See the
[method guide](spearman_correlation.md).

## Regression

Use `linear_regression` or `logistic_regression` for adjusted associations. See the
[method guide](regression_models.md).

## Pearson correlation

See the [method guide](pearson_correlation.md).

## Bland-Altman agreement

See the [method guide](bland_altman.md).

## Chi-square test of independence

See the [method guide](chi_square_independence.md).

## Repeated measures

Use `repeated_measures` for a numeric outcome across categorical visits
within subjects. The model fits group, visit, and their interaction with a
subject random intercept. Set `contrast` to two groups in subtraction order
and choose `contrast_visit`. The report shows estimated group means by visit,
the planned comparison, and residuals. Interval and p-value for this single
comparison are unadjusted. Review the random-intercept and missing-data
assumptions for each study.

```mermaid
flowchart LR
    A[One outcome per subject and visit] --> B[Validate visit keys and group membership]
    B --> C[Fit random-intercept model]
    C --> D[Estimate means by group and visit]
    D --> E[Compare requested groups at selected visit]
    E --> F[Table, figure caption and report]
```

## Ridge logistic regression

Use `ridge_logistic` for a binary outcome and numeric predictors. Set the
positive label and predictor columns. The runner stratifies the holdout and
training folds by outcome using the configured seed. Each model learns input
scaling from the rows used to fit it.

Choose ROC AUC (higher is better) or log loss (lower is better). With
`best_mean`, select by the mean score across training folds. With
`most_fold_wins`, select by the number of folds won, then by mean score.
Tied scores favor the stronger penalty. Set `lambda_override` to a value in
the grid and record the reason if you want to use a different penalty.
Use training evidence for the override so the holdout can serve as the
final evaluation.

The report includes fold assignments (0 identifies the holdout), individual
fold scores, mean and standard deviation for each candidate, win counts,
the recommended and final penalties, and holdout AUC and log loss.

```mermaid
flowchart LR
    A[Validate binary outcome and numeric inputs] --> B[Stratify training and holdout]
    B --> C[Score lambda candidates on training folds]
    C --> D[Recommend lambda]
    D --> E[Apply override if configured]
    E --> F[Refit on all training rows]
    F --> G[Score the holdout]
    C --> H[Export tuning evidence]
    G --> H
```


See also the [classification model comparison](classification_compare.md): nested, stratified
cross-validation of ridge, elastic-net, and PCA + LDA models.
