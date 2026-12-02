# Analysis guide

## Start with your study question

```mermaid
flowchart TD
    Q{"What do you want to learn?"}
    Q -->|"Compare groups or visits"| O{"What kind of outcome?"}
    Q -->|"Relate two measurements"| R{"Association or agreement?"}
    Q -->|"Adjust for other variables"| J{"What kind of outcome?"}
    Q -->|"Predict a binary outcome"| P["Ridge tuning or classifier comparison"]

    O -->|"Numeric"| D{"Who contributed the measurements?"}
    O -->|"Categorical"| C{"Independent or paired?"}
    D -->|"Different subjects"| I["Independent numeric groups"]
    D -->|"Same subjects at two visits"| A["Paired t-test or signed-rank"]
    D -->|"Repeated visits with group and time effects"| M["Repeated-measures mixed model"]
    C -->|"Independent"| F["Fisher exact or chi-square"]
    C -->|"Same subjects, binary outcome at two visits"| N["Exact McNemar"]

    R -->|"Linear or monotonic association"| S["Pearson or Spearman"]
    R -->|"Agreement in the same units"| B["Bland–Altman"]
    J -->|"Numeric"| L["Linear regression"]
    J -->|"Binary"| G["Logistic regression"]
```

For independent numeric groups, use this second map. Start by deciding
whether the study question concerns **means** or **rank distributions**.

```mermaid
flowchart TD
    A{"What should the comparison describe?"}
    A -->|"Means"| M{"How many groups?"}
    A -->|"Rank distributions"| R{"How many groups?"}
    M -->|"Two"| T["Welch t-test"]
    M -->|"Three or more"| G{"Which result do you need?"}
    G -->|"Omnibus with unequal variances"| W["Welch ANOVA"]
    G -->|"Pairwise mean differences with common variance"| H["One-way ANOVA and Tukey"]
    R -->|"Two"| X["Wilcoxon rank-sum"]
    R -->|"Three or more"| Y["Kruskal–Wallis and Dunn"]
```

Use the linked methods below to confirm the data roles, assumptions, and
settings. A method's assumptions depend on its model and study design.
For example, the paired t-test concerns the distribution of **within-subject
differences**. The template currently has no dedicated time-to-event or
count-rate regression workflow.

## Choose a method

Start with the study design and the quantity you want to estimate. For example,
use a paired workflow when the same subjects contribute both measurements.
Check the linked guide for assumptions and [data layouts](../data/README.md)
for CSV examples. To try a row below, run `Rscript 00_run.R <example>` from
the repository root. Use the method value when configuring your own analysis.

| Study question | Method in `00_run.R` | Example |
| --- | --- | --- |
| How much do two independent group means differ? | [`welch_t_test`](welch_tests.md) | `endpoint_welch` |
| Do three or more independent group means differ, allowing unequal variances? | [`welch_anova`](welch_tests.md) | `endpoint_welch_anova` |
| Which group means differ under the one-way ANOVA model? | [`one_way_anova`](#one-way-anova-and-tukey) | `endpoint` |
| How do ranks compare between two independent groups? | [`wilcoxon_rank_sum`](wilcoxon_rank_sum.md) | `endpoint_wilcoxon` |
| How do ranks compare across independent groups and their pairwise contrasts? | [`kruskal_dunn`](kruskal_dunn.md) | `endpoint_kruskal` |
| What is the mean within-subject difference between two visits? | [`paired_t_test`](paired_visits.md) | `visits_paired_t` |
| Do within-subject differences show a rank-based shift? | [`wilcoxon_signed_rank`](paired_visits.md) | `visits_signed_rank` |
| How do numeric outcomes vary by group and visit across repeated measurements? | [`repeated_measures`](#repeated-measures) | `visits` |
| How do binary event odds compare between independent groups? | [`fisher_exact`](fisher_exact.md) | `responders_fisher` |
| Do paired binary outcomes change between visits? | [`mcnemar_exact`](mcnemar_exact.md) | `paired_binary_mcnemar` |
| Are two categorical variables associated? | [`chi_square_independence`](chi_square_independence.md) | `responders_chisq` |
| How strongly do two numeric variables vary together linearly? | [`pearson_correlation`](pearson_correlation.md) | `measurements_pearson` |
| How strongly do two measurements vary together in rank order? | [`spearman_correlation`](spearman_correlation.md) | `measurements_spearman` |
| How closely do two measurements in the same units agree? | [`bland_altman`](bland_altman.md) | `methods_agreement` |
| How is a predictor associated with a numeric outcome after adjustment? | [`linear_regression`](regression_models.md) | `regression_linear` |
| How is a predictor associated with the odds of an event after adjustment? | [`logistic_regression`](regression_models.md) | `classification_logistic` |
| How well does a tuned ridge model predict a binary outcome? | [`ridge_logistic`](#ridge-logistic-regression) | `ridge` |
| How do classifiers compare on the same nested assessment folds? | [`classification_compare`](classification_compare.md) | `classification_compare`, `classification_compare_extended` |

## One-way ANOVA and Tukey

### `one_way_anova`

- **Data roles** — Map `id`, numeric `outcome`, and categorical `group` for one row per independent subject.
- **Assumptions** — Use a common within-group variance and approximately normal residuals for the model-based inference.
- **Settings to change** — Use `group_levels` to set display and contrast order. Set `confidence` for simultaneous Tukey intervals and `annotate` to a contrast label or `NULL` for the figure.
- **What runs and what you get** — Fit ANOVA, then compute all Tukey comparisons. Read the omnibus and pairwise tables, group plot, and residual plot.
- **Try it** — `Rscript 00_run.R endpoint`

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

### `repeated_measures`

- **Data roles** — Map `id`, numeric `outcome`, `group`, and categorical visit column `time`. Keep one row per subject and visit.
- **Assumptions** — Subjects are independent. The fitted model uses a subject random intercept, with a group-by-visit interaction and conditional residual assumptions. Review the missing-data mechanism when visits are incomplete.
- **Settings to change** — Set `group_levels` and `time_levels` to the intended order. Set `contrast` to two groups in subtraction order, `contrast_visit` to the planned visit, and `confidence` to the desired interval level.
- **What runs and what you get** — Fit the mixed model, estimate group means by visit, and export the planned contrast, trajectory plot, and residual diagnostic.
- **Try it** — `Rscript 00_run.R visits`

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

### `ridge_logistic`

- **Data roles** — Map `id`, binary `outcome`, its `positive` label, and complete numeric `predictors`. Use one row per subject.
- **Assumptions** — Subjects are independent and the training, validation, and holdout data represent the intended prediction setting. Each split needs both classes.
- **Settings to change** — Use `folds`, `holdout`, and `seed` for the split design. Change `lambda_grid` to explore penalty strength. Choose `metric` and `selection` before tuning. Set `lambda_override` to a grid value and record `override_reason` for a predeclared penalty.
- **What runs and what you get** — Score candidates on training folds, refit the chosen setting on training data, and export tuning evidence and holdout performance.
- **Try it** — `Rscript 00_run.R ridge`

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
cross-validation of multiple binary classifiers.
