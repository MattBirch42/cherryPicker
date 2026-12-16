# cherryPicker

cherryPicker is an R package of interactive Shiny apps for exploring tabular data.
The first app, **Cherry Picker**, lets you pick out individual points on a scatter plot and export those rows.

---

## Features

- **Scatter plot with marginal histograms**: choose any two columns; points are drawn with WebGL, so larger datasets stay responsive.
- **Point selection**: click or lasso points to select them. A counter shows how much of the data is selected.
- **Compare**: view the plot without the selected points.
- **Export**: download the selected rows as CSV.
- **File support**: upload `.csv` or `.parquet` files, or pass a data frame, tibble or tsibble from R.
- **Filtering**: optional filters for every column (date ranges, numeric sliders, value lists), with a "filter first?" prompt for large uploads.
- **Date detection**: text columns holding dates (including Excel serial dates) are converted automatically.

---

## Installation

You can install the development version directly from GitHub:

```r
# install.packages("devtools")
devtools::install_github("mattbirch42/cherryPicker")
```

## Usage

```r
library(cherryPicker)

# explore a dataset you already have
cherry_picker(mtcars)

# or start in upload mode, as used for hosted deployments
run_app()
```

---

## Package structure

The code is split in layers, so new apps can reuse everything except their own plot and controls:

| Files | Layer |
|---|---|
| `R/fct_*.R`, `R/plot_*.R` | Plain functions with no Shiny: reading files, preparing data, filtering, selections, plots |
| `R/mod_*.R` | Shiny modules, one per piece of the screen |
| `R/tool_*.R` | App variants ("tools"). Each defines its own sidebar, main panel and server |
| `R/app_shell.R` | The frame every tool runs in: data upload, filtering, footer |
| `R/app_config.R` | Shared settings such as the large-data threshold |
| `R/run_app.R` | Exported launchers |

To add a new app, see the notes at the top of `R/tool_registry.R`.
