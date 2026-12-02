# Welch t-test and Welch ANOVA

## Method cards

### `welch_t_test`

- **Data roles** — Map `id`, numeric `outcome`, and `group` for one row per independent subject.
- **Assumptions** — Observations are independent. Approximate within-group normality matters particularly for small samples. Group variances may differ.
- **Settings to change** — Set `groups` to two labels in first-minus-second order. Set `alternative` for a prespecified direction and `confidence` for the interval. Toggle `annotate` for the plot caption.
- **What runs and what you get** — Select the two groups and account for exclusions, then estimate the mean difference and export the interval, t statistic, Welch degrees of freedom, and p-value.
- **Try it** — `Rscript 00_run.R endpoint_welch`

### `welch_anova`

- **Data roles** — Map `id`, numeric `outcome`, and `group` with three or more groups.
- **Assumptions** — Subjects are independent, each group has positive variance, and approximate within-group normality matters particularly for small samples.
- **Settings to change** — Set `group_levels` to the groups and display order. Toggle `annotate` to show or hide the omnibus result in the figure.
- **What runs and what you get** — Summarize groups, then export the omnibus Welch F statistic, degrees of freedom, and p-value.
- **Try it** — `Rscript 00_run.R endpoint_welch_anova`

Use these for a numeric endpoint with one row per subject when group variances
may differ (layout in [data layouts](../data/README.md); example: the endpoint CSV).

- `welch_t_test`: two groups. `groups` lists the labels in order and the
  difference is first minus second, so `c("High", "Control")` is High - Control.
  Other groups in the file are excluded and listed in `excluded_groups`.
  Uses `stats::t.test(var.equal = FALSE)` with `alternative` (default
  `"two.sided"`) and `confidence` (default 0.95). Reports n, mean and SD per
  group, the mean difference with its interval, t, Welch df, and p.
- `welch_anova`: three or more groups from `group_levels`, using
  `stats::oneway.test(var.equal = FALSE)`. It reports group summaries and the
  omnibus F, numerator and denominator df, and p only. **It does not run
  pairwise comparisons.** Use `kruskal_dunn` or `one_way_anova` if you need them.
- `annotate`: `TRUE` (default) or `FALSE` for the figure caption; tables are unchanged.
- No extra R packages are needed.

```mermaid
flowchart LR
    A[One endpoint per subject] --> B{Method}
    B -->|welch_t_test| C[Select two groups in order]
    C --> D[Exclude and count other groups]
    C --> E[t.test, var.equal = FALSE]
    B -->|welch_anova| F[Declare three or more groups]
    F --> G[oneway.test, var.equal = FALSE]
    E --> H[Group summaries, comparison table, CSV, report]
    G --> I[Group summaries, omnibus table, CSV, report]
    D --> H
```
