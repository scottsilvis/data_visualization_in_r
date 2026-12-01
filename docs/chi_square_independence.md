# Chi-square test of independence

Use `chi_square_independence` for two categorical variables, one row per subject
(layout in [data layouts](../data/README.md); example: the responders CSV, treatment by response).

- `row`, `column`: exact CSV headers. `row_levels`, `column_levels`: display order
  covering every observed value, or `NULL` to sort observed values.
- Test: `stats::chisq.test(correct = FALSE)`, Pearson chi-square with no continuity
  correction, on the full table. Reported: observed and expected counts, standardized
  residuals (large absolute values, roughly above 2, mark cells that drive the
  association), chi-square, df and p-value.
- Sparse cells: if any expected count is below 5 the approximation may be unreliable.
  The workflow records this in the test table, the methods text, the figure caption
  and an R warning that the report shows. **For sparse 2x2 data use `fisher_exact`.**
- Missing values exclude the subject (counted). A declared level with no subjects is an
  empty margin and is rejected; so is a variable with fewer than two observed levels.

```mermaid
flowchart LR
    A[One row per subject] --> B[Exclude subjects with missing values]
    B --> C{Empty margin or fewer than 2 levels?}
    C -->|yes| D[Stop with error]
    C -->|no| E[chisq.test, correct = FALSE]
    E --> F[Observed, expected, standardized residuals]
    E --> G{Expected count below 5?}
    G -->|yes| H[Warn in report; suggest fisher_exact for 2x2]
    F --> I[CSV and report]
    H --> I
```
