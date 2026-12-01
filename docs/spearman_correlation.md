# Spearman correlation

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
