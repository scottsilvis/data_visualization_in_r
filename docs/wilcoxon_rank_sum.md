# Wilcoxon rank-sum test

Use `wilcoxon_rank_sum` to compare two independent groups on a numeric or
ordinal-like endpoint with one row per subject (layout in
[data layouts](../data/README.md)). Reuses the synthetic endpoint CSV.

- `groups`: two labels from the CSV. The order sets the direction, so
  `c("High", "Control")` is High - Control. Other groups are excluded and
  listed in `excluded_groups.csv` and the methods text.
- `alternative`: `"two.sided"` (default), `"greater"` (first group tends to be
  larger) or `"less"`. Swapping `groups` reverses what `"greater"` means.
- Test: `stats::wilcox.test(first, second, exact = FALSE, correct = TRUE)`.
  The normal approximation includes the tie correction. The continuity
  correction is always applied; it is not a setting.
- W is the first group's rank sum minus n1(n1 + 1)/2.
- `annotate`: `TRUE` (default) or `FALSE` for the figure caption. The table is
  unchanged either way.
- No extra R packages are needed.

The test addresses stochastic ordering, and reads as a median shift only when the
group distributions have similar shapes.

```mermaid
flowchart LR
    A[One endpoint per subject] --> B[Select two groups in order]
    B --> C[Exclude and count other groups]
    B --> D[wilcox.test with ties, normal approximation]
    D --> E[Comparison table and CSV]
    D --> F[Optional figure caption]
    C --> G[Report and methods text]
    E --> G
```
