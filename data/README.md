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

## Binary outcome in independent groups

Used by `fisher_exact`. One row per subject with a group and one outcome column
holding two labels (for example `Yes` and `No`). Blank outcomes are excluded and
counted. Groups other than the two in `groups` are excluded and reported. See the
[responders CSV](examples/responders.csv).

```csv
subject_id,treatment,response
Control-01,Control,No
High-01,High,Yes
```

## Binary outcome at two visits

Used by `mcnemar_exact`. The layout matches the repeated-measures layout, with a
label such as `Yes` or `No` instead of a number. Subject ID plus visit must be
unique. A subject is excluded if either selected visit has no row or a blank
outcome. See the [paired binary CSV](examples/paired_binary.csv).

```csv
subject_id,treatment,visit,response
High-01,High,Baseline,No
High-01,High,Week 8,Yes
```

## Two measurements per subject

Used by `spearman_correlation`. One row per subject with unique IDs and two
numeric columns named by `x` and `y` in `00_run.R`. Blank cells exclude the
subject. The [classification CSV](examples/classification.csv) works as an example
(`measurement_a` and `measurement_b`).

## Regression

Used by `linear_regression` and `logistic_regression`. One row per subject with
unique IDs, an outcome column, a predictor column, and any covariate columns.
Numeric columns must hold numbers. Columns declared in `categorical_levels` hold
labels. A blank cell excludes the subject, and exclusions are counted. See the
[regression CSV](examples/regression.csv) (numeric outcome with a categorical
predictor) and the [classification CSV](examples/classification.csv) (binary
`response` with numeric predictors).

```csv
subject_id,treatment,age,sex,value
R001,Control,56,F,15
R002,Control,50,M,13.19
```

## Two measurements per subject, same units

Used by `bland_altman`, and the same one-row-per-subject layout as the Spearman and
Pearson examples above. Both columns must use the same units. See the
[method comparison CSV](examples/method_comparison.csv).

```csv
subject_id,device_a,device_b
M001,98.2,95.9
M002,110.4,
```

## Two categorical variables

Used by `chi_square_independence`. One row per subject with two label columns.
A blank cell excludes the subject. The [responders CSV](examples/responders.csv)
works as an example (`treatment` by `response`).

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

## Binary classification model comparison

Used by `classification_compare`. The layout is the binary classification layout
above: one row per subject, unique IDs, a complete two-label outcome, and finite
numeric predictors. Duplicate IDs are rejected. Add an optional site column
and set `site` in `00_run.R` to stratify folds by site and outcome. Every
site-by-outcome group needs enough subjects for the requested folds. Tree,
forest, boosting, and neural-network models need at least two predictors that
vary within the rows used to fit them, and a number of subjects that supports the
requested folds. Missing values are not imputed; every predictor must be finite. See
the [classification CSV](examples/classification.csv) and the
[comparison guide](../docs/classification_compare.md).

```csv
subject_id,site,response,measurement_a,measurement_b,measurement_c
001,North,Yes,1.2,3.4,0.5
002,South,No,0.8,4.1,0.2
```