# Exact McNemar test

Use `mcnemar_exact` for a binary outcome measured at two visits on the same
subjects in one group (layout in [data layouts](../data/README.md); example:
the paired binary CSV). Pairing, duplicate-key rejection, and incomplete-pair
accounting are shared with the paired numeric workflows (see
[paired visits](paired_visits.md)).

- Set `group_level` and `visits`, then declare `event` and `non_event` as
  distinct outcome labels. Either label may be absent from the complete pairs.
  Complete pairs with an unexpected label raise an error. Older configurations
  that omit `non_event` can still run when the event occurs.
- Output: the paired 2x2 table (rows are the first visit, columns the second),
  both discordant directions (event at the first visit only, event at the second
  only), the comparison, and the `pairing` and `excluded_subjects` tables.
- Test: the two-sided exact binomial test, `stats::binom.test(first_only,
  discordant, p = 0.5)`, on discordant pairs only. Concordant pairs do not
  contribute.
- With no discordant pairs the test cannot be computed. The p-value is blank,
  `status` says so, and the methods text and caption report it.
- `annotate`: `TRUE` (default) or `FALSE`; tables are unchanged.

```mermaid
flowchart LR
    A[Visits CSV with binary outcome] --> B[Select group and two visits]
    B --> C[Match by subject ID]
    C --> D[Exclude incomplete pairs and count them]
    C --> E[Paired 2x2 table]
    E --> F[Count discordant pairs by direction]
    F --> G{Any discordant pairs?}
    G -->|no| H[Report test not computed]
    G -->|yes| I[binom.test, p = 0.5, two-sided]
    H --> J[Tables, CSV and report]
    I --> J
```
