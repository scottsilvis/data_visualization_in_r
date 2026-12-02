# Pearson correlation

## Method card

### `pearson_correlation`

- **Data roles** — Map `id`, numeric `x`, and numeric `y` with one matched row per subject.
- **Assumptions** — Subjects are independent. Pearson describes linear association, and the standard test assumes approximately bivariate normal measurements for inference. Inspect the scatterplot for outliers and curvature.
- **Settings to change** — Choose `x` and `y` for the plot axes. Set `confidence` for the interval and `annotate` for the caption.
- **What runs and what you get** — Analyze complete rows and export r, its interval, the test statistic and p-value, exclusions, and a scatterplot.
- **Try it** — `Rscript 00_run.R measurements_pearson`

Use `pearson_correlation` for two numeric measurements on the same subject, one row
per subject (same layout as Spearman; see [data layouts](../data/README.md)). Results
describe linear association, not causation.

- `x`, `y`: exact CSV headers. Subjects missing either value are excluded and
  listed; the `subjects` table has the counts.
- `stats::cor.test(method = "pearson")` gives r, the t statistic, df and p-value. The
  confidence interval (`confidence`, default 0.95) uses the Fisher z transformation.
  The interval and p-value assume approximately bivariate normal data, and r is
  sensitive to outliers; look at the scatterplot. Use `spearman_correlation` for
  monotonic or rank-based association.
- Constant inputs are rejected, and at least four complete subjects are required
  for the interval.

```mermaid
flowchart LR
    A[One row per subject] --> B[Exclude subjects with missing values]
    B --> C{Constant input or fewer than 4 complete?}
    C -->|yes| D[Stop with error]
    C -->|no| E[cor.test, pearson]
    E --> F[r, interval, t, df, p, scatterplot]
    B --> G[Missing counts]
    F --> H[CSV and report]
    G --> H
```
