# Spearman correlation

## Method card

### `spearman_correlation`

- **Data roles** — Map `id`, numeric `x`, and numeric `y` with one matched row per subject.
- **Assumptions** — Subjects are independent. Spearman summarizes monotonic association. The bootstrap treats subject rows as exchangeable.
- **Settings to change** — Set `confidence` for the percentile interval, `bootstrap_replicates` to change Monte Carlo precision, and `seed` to reproduce the resampling. Toggle `annotate` for the caption.
- **What runs and what you get** — Rank complete measurements, bootstrap whole subjects, and export rho, the approximate p-value, the interval, unusable resample counts, and a scatterplot.
- **Try it** — `Rscript 00_run.R measurements_spearman`

Use `spearman_correlation` for two numeric measurements on the same subject,
one row per subject (layout in [data layouts](../data/README.md); example: the
classification CSV, using two of its measurement columns). Results describe
monotonic association, not causation.

- `x`, `y`: exact CSV headers. Subject IDs must be unique. Subjects missing
  either value are excluded and listed; the `subjects` table gives the counts.
  Constant inputs are rejected because rho is undefined.
- Test: `stats::cor.test(method = "spearman", exact = FALSE)`. The p-value is a
  t-distribution approximation, and ties get average ranks.
- Interval: percentile bootstrap that resamples whole subject rows. Set
  `confidence` (default 0.95), `bootstrap_replicates` (whole number of at least
  100, default 2000), and `seed`. The seed makes the interval reproducible and
  does not change your R session's random state. A resample where `x` or `y` is
  constant is unusable; these are counted in `unusable_replicates`, omitted, and
  noted in the methods text.
- `annotate`: `TRUE` (default) or `FALSE`; tables are unchanged.

```mermaid
flowchart LR
    A[One row per subject] --> B[Exclude subjects with missing values]
    B --> C{Constant input?}
    C -->|yes| D[Stop with error]
    C -->|no| E[cor.test, spearman, exact = FALSE]
    C -->|no| F[Bootstrap whole rows with fixed seed]
    F --> G[Count unusable resamples, percentile interval]
    E --> H[Tables, scatterplot, CSV and report]
    G --> H
```
