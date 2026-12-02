# Kruskal–Wallis and Dunn comparisons

## Method card

### `kruskal_dunn`

- **Data roles** — Map `id`, numeric or numerically coded ordinal `outcome`, and `group` for independent subjects.
- **Assumptions** — Observations are independent. A location interpretation requires comparable group distribution shapes.
- **Settings to change** — Set `group_levels` for ordering. Keep `p_adjust = "holm"` unless you have planned a different multiplicity procedure for the full set of pairs. Set `annotate` to one contrast or `NULL`.
- **What runs and what you get** — Compute the omnibus rank test and all Dunn comparisons. Export raw and adjusted p-values and the selected figure annotation.
- **Try it** — `Rscript 00_run.R endpoint_kruskal`

Use `kruskal_dunn` for a numeric or ordinal-like endpoint measured once per
independent subject, when a rank-based comparison of groups is preferred over
ANOVA. Input layout matches the ANOVA workflow (see [data layouts](../data/README.md)).

- Omnibus: tie-corrected Kruskal–Wallis test, reported as the chi-square
  statistic, degrees of freedom (groups minus one), and p-value.
- Post hoc: Dunn's z test for every pair, using the pooled ranks and a
  tie-corrected variance. The contrast is the later declared level minus the
  earlier one; a positive z means a higher mean rank for the first-named group.
- Adjustment: `p_adjust` defaults to `"holm"` and is applied across all pairs
  in the analysis (the comparison family). Any `stats::p.adjust.methods` value is valid.
- Annotation: `annotate` picks one reported contrast for the figure caption, or
  `NULL`. It never changes the table, CSV, or report.
- No new R packages are required; the test and Dunn statistics use base R `stats`.

Interpretation notes: the test compares rank distributions, not medians, unless
group shapes are similar. Dunn comparisons are usually run after a significant
omnibus test, but this workflow always reports every pair.

```mermaid
flowchart LR
    A[One endpoint per subject] --> B[Validate groups and outcomes]
    B --> C[Kruskal-Wallis omnibus test]
    B --> D[Rank pooled data, Dunn z for every pair]
    D --> E[Adjust p-values across all pairs]
    E --> F[Selected figure annotation]
    E --> G[Full report and CSV]
    C --> G
```
