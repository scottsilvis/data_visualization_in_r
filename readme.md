# R Study Analysis Template

A reusable RStudio project for running statistical analyses and comparing
binary classifiers. Fork it for each study and configure the datasets,
methods, contrasts, and model settings in [`00_run.R`](00_run.R).

**[Set up and run a study](instructions.md)** · **[Choose an analysis](docs/README.md)** · **[Prepare your data](data/README.md)**

## Study workflow

[![From study settings to results workflow](docs/images/study-workflow.svg)](docs/images/study-workflow.svg)

[Editable workflow diagram](docs/images/study-workflow.drawio)

Each run produces an HTML report, CSV tables, figures, editable methods prose,
and a record of the code, inputs, and settings used. The included synthetic
datasets let you try the workflows before configuring your own study.

## Repository layout

| Folder | Contents |
| --- | --- |
| [data/](data/README.md) | Input layouts and synthetic examples |
| [docs/](docs/README.md) | Decision map, method cards, and workflow diagrams |
| [r/](r/README.md) | Study runner, analysis methods, and reporting code |
| [tests/](tests/README.md) | Automated software checks |
| [test/](test/README.md) and [figs/](figs/README.md) | Standalone example generator and figure output |
