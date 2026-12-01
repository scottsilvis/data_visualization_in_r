# Bland-Altman agreement

Use `bland_altman` to compare two measurement methods in the same units, one pair
per subject (layout in [data layouts](../data/README.md)).

- `first`, `second`: exact CSV headers. The difference is **first minus second**, so
  reversing them negates the bias and swaps the sign and order of the limits.
- Plot: each difference against the pair mean, with lines labeled for the mean bias,
  the upper limit of agreement, and the lower limit of agreement.
- Report: complete and excluded subjects, bias, SD of differences, and the limits
  (bias +/- 1.96 SD), in the CSV, report, caption and methods text.
- Assumptions: pairs are independent (one per subject), differences are
  approximately normal, and their mean and spread do not change with the
  measurement level. Look for trends or funnel shapes in the plot. The limits are
  estimates without a confidence interval here, and whether they are acceptable is a
  scientific judgment.

```mermaid
flowchart LR
    A[One pair per subject] --> B[Exclude incomplete pairs and count them]
    B --> C[Difference = first - second; mean of pair]
    C --> D[Bias and SD of differences]
    D --> E[Limits: bias +/- 1.96 SD]
    E --> F[Agreement table, plot and methods text]
    B --> F
```
