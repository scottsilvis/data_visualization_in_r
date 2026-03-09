# Scientific Data Visualization in R (ggplot2)

A lightweight, publication-focused R workflow for loading data, creating analysis-ready objects, and generating consistent ggplot2 figures for manuscripts, posters, and reports.

## Goals
- Reproducible figure generation (same inputs → same outputs)
- Consistent styling across plots (fonts, sizes, themes, colors)
- Script-per-figure-type so it’s easy to reuse and extend

---

## Repository Structure

```
.
├─ data/
│ ├─ raw/ # original, immutable exports (csv/xlsx/etc.)
│ └─ processed/ # derived data (optional; keep small)
├─ figs/
│ ├─ draft/ # quick iter plots
│ └─ final/ # publication-ready exports
├─ r/
│ ├─ 00_setup.R # packages, theme, global helpers
│ ├─ 01_load_data.R # data input + assignment
│ ├─ plot_scatter.R
│ ├─ plot_line.R
│ ├─ plot_bar.R
│ ├─ plot_box_violin.R
│ ├─ plot_hist_density.R
│ ├─ plot_heatmap.R
│ └─ plot_facets.R
└─ README.md
```
---

## Quick Start

1. Put your raw exports in `data/raw/` (e.g., `data/raw/experiment.csv`)

2. Run setup + load:

```r
source("R/00_setup.R")
source("R/01_load_data.R")
```

3. Generate plots (examples):

```r
source("R/plot_scatter.R")
source("R/plot_line.R")
```
---

## Conventions

- Keep data/raw/ immutable; don’t edit files in place.
- Do all cleanup/reshaping in R/01_load_data.R.
- Save “final” figures in figs/final/ with fixed size + DPI.

---

## Export Recommendations (Publication)

-- Raster: PNG at 300–600 DPI
-- Vector: PDF or SVG for Illustrator/Inkscape
-- Use consistent units (inches) and a fixed theme

---

## Dependencies

- ggplot2, dplyr, readr (or readxl), janitor, here, scales
- Optional: patchwork (multi-panel), ggpubr (quick annotations)

## Notes

Edit R/00_setup.R to set your preferred theme, base font, and default export sizes.