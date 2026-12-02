# Paired visits: t-test and signed-rank

## Method cards

### `paired_t_test`

- **Data roles** — Map `id` for pairing, numeric `outcome`, `time` for visit labels, and `group` for group membership.
- **Assumptions** — Differences are independent between subjects and approximately normal within the analysis population.
- **Settings to change** — Set `group_level` to the intended group and `visits` to two visits in first-minus-second order. Set `alternative` for a prespecified direction and `confidence` for the interval. Toggle `annotate` to control the caption.
- **What runs and what you get** — Match complete pairs, report exclusions, then export the mean difference, interval, t statistic, p-value, and paired plot.
- **Try it** — `Rscript 00_run.R visits_paired_t`

### `wilcoxon_signed_rank`

- **Data roles** — Map `id`, numeric `outcome`, `time`, and `group` as for the paired t-test.
- **Assumptions** — Pairs are independent between subjects. A location-shift interpretation assumes a roughly symmetric distribution of differences. The approximation ranks nonzero differences.
- **Settings to change** — Set `group_level` and `visits` to select pairs and subtraction order. Set `alternative` for a prespecified direction and `annotate` for the caption.
- **What runs and what you get** — Match complete pairs, count zero differences, rank the nonzero absolute differences, and export V, the p-value, and the paired plot.
- **Try it** — `Rscript 00_run.R visits_signed_rank`

Use `paired_t_test` or `wilcoxon_signed_rank` to compare two visits within one
treatment group, with one row per subject and visit (layout in
[data layouts](../data/README.md); example: the visits CSV).

- `group_level`: one group label. `visits`: two visit labels. The difference is
  the first visit minus the second, so `c("Week 8", "Baseline")` is Week 8 -
  Baseline. Reversing the order flips the sign and the meaning of `"greater"`.
- `alternative`: `"two.sided"` (default), `"greater"` or `"less"`.
- Pairing: matched by subject ID, not row order. Duplicate subject-visit rows
  are an error. A subject is excluded if either visit has no row or a blank
  outcome. The `pairing` table gives eligible, analyzed, and excluded subjects
  and missing rows and outcomes by visit. `excluded_subjects` lists each one.
- Paired t-test: `stats::t.test(first, second, paired = TRUE)`. Set `confidence`
  (default 0.95). Assumes roughly normal differences. Errors if all differences
  are identical.
- Signed-rank: `stats::wilcox.test(first, second, paired = TRUE, exact = FALSE,
  correct = TRUE)`. Zero differences are dropped before ranking, tied absolute
  differences get average ranks and a variance tie correction, and the
  continuity correction is applied. V is the rank sum of positive differences.
  The test errors if every difference is zero.
- `annotate`: `TRUE` (default) or `FALSE` for the figure caption; tables are
  unchanged. The figure draws one line per subject pair.
- No extra R packages are needed.

```mermaid
flowchart LR
    A[Visits CSV] --> B[Select group and two visits]
    B --> C[Match by subject ID]
    C --> D[Exclude incomplete pairs and count them]
    C --> E[Difference = first - second]
    E --> F[t.test or wilcox.test, paired]
    D --> G[Pairing and excluded tables]
    F --> H[Comparison table, CSV and report]
    F --> I[Paired plot and optional caption]
    G --> H
```
