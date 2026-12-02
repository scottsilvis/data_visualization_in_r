# Standalone example generator

[generate_test_data.R](generate_test_data.R) creates a repeatable synthetic
dataset for standalone plotting scripts. Run it from the repository root with
`Rscript test/generate_test_data.R`. It writes `data/raw/experiment.csv`.

The study runner uses the checked-in [synthetic CSVs](../data/examples/README.md).
The automated software checks live in [tests/](../tests/README.md).
