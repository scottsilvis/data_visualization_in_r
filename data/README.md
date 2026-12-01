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

The `kruskal_dunn` method uses this same layout and the same
[endpoint CSV](examples/endpoint.csv).

The `wilcoxon_rank_sum` method also uses this layout. The file may contain more
groups than the two named in `groups`; rows from the others are excluded and
listed in the `excluded_groups` table with their input and observed row counts.
The other groups' outcomes are not checked or analyzed.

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

## Paired visits

The `paired_t_test` and `wilcoxon_signed_rank` methods use the repeated-measures
layout above (the [visits CSV](examples/visits.csv)). Pairs are matched by
subject ID within the chosen `group_level`. Subject ID plus visit must be
unique. A subject is excluded when either selected visit has no row or a blank
outcome. Pairing counts and excluded subjects appear in the `pairing` and
`excluded_subjects` tables.

## Paired measurements

Store a pair as two rows with the same subject ID and different condition
labels. One row per subject–condition combination preserves the pairing and
lets you identify incomplete pairs. Use this layout when adding a paired
workflow. The current methods are documented in the
[analysis guide](../docs/analyses.md).

## Binary classification

Use one row per subject, one outcome column with two labels, and at least two
numeric predictor columns. Declare the positive label in `00_run.R`. The ridge
workflow requires complete outcomes and finite predictors. See the synthetic
[classification CSV](examples/classification.csv) for a runnable template.

```csv
subject_id,response,measurement_a,measurement_b
001,Yes,1.2,3.4
002,No,0.8,4.1
```
