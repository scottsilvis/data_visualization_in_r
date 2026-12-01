# Fisher exact test

Use `fisher_exact` for a binary outcome in two independent groups, one row per
subject (layout in [data layouts](../data/README.md); example: the responders CSV).

- `groups`: two labels in order. `event`: the outcome label counted as the event.
  The outcome must have exactly one other label among analyzed rows.
- Odds ratio direction: **event odds in the first group divided by event odds in
  the second** (also written to the `odds_ratio_direction` column). It is the
  conditional maximum likelihood estimate from `stats::fisher.test`, with an
  exact interval at `confidence` (default 0.95). The p-value is exact;
  `alternative` is `"two.sided"` (default), `"greater"`, or `"less"`.
- Output: the full 2x2 table with event counts and proportions, per-group row
  accounting (missing outcomes are excluded and counted), the comparison, and
  excluded groups.
- Zero cells are kept. The odds ratio can be 0 or `Inf`, and an interval limit
  can be `Inf`. A table with an empty row or column (for example no events at
  all) is rejected because the odds ratio is undefined.
- `annotate`: `TRUE` (default) or `FALSE`; tables are unchanged.

```mermaid
flowchart LR
    A[One binary outcome per subject] --> B[Select two groups in order]
    B --> C[Exclude other groups and missing outcomes]
    C --> D[Build 2x2 table: event, non-event]
    D --> E{Empty margin?}
    E -->|yes| F[Stop with error]
    E -->|no| G[fisher.test]
    G --> H[Table, odds ratio, exact p, CSV and report]
```
