[![Project Status: WIP - The project is being actively developed, but not yet appropriate for public use.](https://www.repostatus.org/badges/latest/wip.svg)](http://www.repostatus.org/#wip)

ShapeToolKit: Morphometric Shape Analysis and Visualization Tools
========================================================


## Overview

ShapeToolKit is a comprehensive R package for morphometric shape analysis, providing tools for:

- **Shape Analysis**: Elliptical Fourier Analysis (EFA) and Principal Component Analysis (PCA)
- **Image Processing**: Advanced image splitting and morphing capabilities
- **Visualization**: Advanced plotting functions for hull plots, contour plots, and boxplots  
- **Data Processing**: Shape preprocessing, normalization, and statistical analysis
- **Interactive Tools**: Shiny application for interactive shape analysis and morphing

## Installation

You can install ShapeToolKit from GitHub using:

```r
# Install devtools if you haven't already
install.packages("devtools")

# Install ShapeToolKit
devtools::install_github("CHassenbach/ShapeToolKit")
```

## Quick Start

```r
library(ShapeToolKit)

# Launch the interactive app
run_shape_app()

# Analyze shapes in a directory
result <- shape_analysis(
  shape_dir = "path/to/your/shapes",
  output_file = "analysis_results.xlsx",
  seed = 42
)

# Create overview plots
overview <- Haug_overview(
  data = your_data,
  cols = c("PC1", "PC2", "PC3", "PC4"),
  group_col = "species",
  export_options = list(pdf = TRUE)
)
```

See the [getting-started vignette](vignettes/getting-started.Rmd) for installation
details, the app's section layout, and optional video export.

## Main Functions

### Shape Analysis
- `shape_analysis()`: Perform EFA and PCA on outline images. The `seed` argument
  defaults to 42 and is reset for each analysis; the caller's random state is restored.
- `Haug_overview()`: Generate multi-panel overview plots
- `shape_plot()`: Create customizable shape plots
- `cluster_plot()`: Generate cluster analysis plots

### Image Processing & Morphing
- `split_image()`: Split images at specified positions with mirroring options
- `morph_shapes()`: Generate morphed shapes
- `morph_shapes_ui()` / `morph_shapes_server()`: Shiny module for image morphing

### Statistics
- `detect_morphospace_gaps()`: Detect empty regions of the PCA morphospace
- `compute_pca_saturation()`: Assess how PCA results change with sample size
- `compute_morphospace_stability()`: Assess how stable the morphospace is across subsamples

### Interactive Application
- `run_shape_app()`: Launch the interactive Shiny application with all features

## Vignettes

The package vignettes describe each section of the app in detail:
`vignette("getting-started")`, `vignette("image-processing")`,
`vignette("shape-analysis")`, `vignette("statistics")`, and
`vignette("visualization")`.

## Requirements

- R >= 4.1.0
- Required packages: ggplot2, dplyr, tidyr, scales, readxl, openxlsx, magick, shiny, shinydashboard, DT, plotly, and others (see DESCRIPTION)

### Optional 3D rotation video export

Ordinary plotting and interactive HTML export do not require the video packages.
To export rotation videos, install them explicitly:

```r
install.packages(c("av", "webshot2", "chromote"))
```

Video export also requires Pandoc and a Chromium-based browser such as Chrome or
Edge. If the browser is not detected, set `CHROMOTE_CHROME` to its executable path.
The app reports missing video packages without installing them automatically.

## Citation

If you use ShapeToolKit in publications, please cite:

> Hassenbach, C. (2025). ShapeToolKit: Morphometric Shape Analysis and Visualization Tools. R package version 0.1.0. https://github.com/CHassenbach/ShapeToolKit

**Important:** ShapeToolKit incorporates code adapted from the Momocs package. Please also cite:

> Bonhomme, V., Picq, S., Gaucherel, C., & Claude, J. (2014). Momocs: Outline Analysis Using R. Journal of Statistical Software, 56(13), 1-24. https://doi.org/10.18637/jss.v056.i13

For Elliptical Fourier Analysis methods, also cite:

> Claude, J. (2008). Morphometrics with R. Springer-Verlag, New York.

You can get citation information in R with:
```r
citation("ShapeToolKit")
```

For detailed attribution information, see `ATTRIBUTION.md`.

## License

GPL (>= 3); see [LICENSE.md](LICENSE.md).

This package incorporates code adapted from Momocs (https://github.com/MomX/Momocs), which is licensed under GPL-2 | GPL-3.

## Contact

For questions and bug reports, please visit: https://github.com/CHassenbach/ShapeToolKit/issues
