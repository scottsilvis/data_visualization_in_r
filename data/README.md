# Data layouts

Use UTF-8 CSV with a single header row. The names chosen in `00_run.R` point
to the exact CSV headers. Keep subject IDs stable across files. Use an empty
cell or `NA` for a missing outcome and use `0` for a measured zero.
IDs, group labels, and visit labels are required on every input row.
Keep study data under `data/local/`.

## Independent groups

One row per subject. Subject IDs must be unique. Each subject belongs to one
group. The synthetic [endpoint CSV](examples/endpoint.csv) is a runnable template.

```csv
subject_id,treatment,value
001,Control,7.2
002,Low,8.5
003,High,9.1
```

## Repeated measures

One row per subject and visit. The combination of subject ID and visit must
be unique. Keep the group fixed per subject and declare visit order in
`00_run.R`. A missing visit can be absent from the CSV or have a blank outcome.
The report counts these separately. See the [visits CSV](examples/visits.csv)
for a runnable template.

```csv
subject_id,treatment,visit,value
001,Control,Baseline,7.2
001,Control,Week 4,
001,Control,Week 8,0
002,Low,Baseline,8.5
002,Low,Week 8,9.2
```

## Paired measurements

Store a pair as two rows with the same subject ID and different condition
labels. One row per subject–condition combination preserves the pairing and
lets you identify incomplete pairs. Use this layout when adding a paired
workflow. The current methods are documented in the
[analysis guide](../docs/analyses.md).
