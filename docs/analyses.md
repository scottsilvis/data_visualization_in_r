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
