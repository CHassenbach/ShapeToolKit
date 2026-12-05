# News

## ShapeToolKit 0.1.0

* Shape Analysis has a "Specimens for automatic harmonic selection" setting. It
  limits the number of harmonics chosen automatically to evenly spaced specimens,
  which saves time on large sets. `shape_analysis()` has a matching
  `harmonic_specimens` argument. The default (all specimens) is unchanged, and the
  setting is ignored when a fixed number of harmonics is given.

* The Shape Analysis outline overlay has Previous and Next buttons next to the
  "Highlight an imported shape" dropdown, so imported shapes can be reviewed in
  order without selecting each one from the list.

* Interactive 2D morphospace plots are now built directly with plotly instead of
  converting the ggplot with `plotly::ggplotly()`, which failed for every plot
  with the installed ggplot2 4.0.4. Hover text shows IDs and coordinates rounded
  to 3 decimals, and clicks still reconstruct shapes from the morphospace.
  `convert_to_interactive_plot()` now takes `(data, x_col, y_col, id_col,
  source_id)` instead of a ggplot object, and builds its plot the same way.

* The clustering module in Statistics has a new Gaussian mixture model (GMM)
  method. It fits the selected variables (at least two, for example PC1 to PC7),
  selects the number of components by BIC, and offers XLSX, CSV, RDS and PDF
  downloads of the results.

* The app has a new "3. Data" section with the Data Import tab. It sits before
  the Statistics and Visualization sections, which use the imported data. The
  gap analysis in Statistics now uses the imported table's PC scores. Sections
  are numbered 1 to 5.

* The documentation has been rewritten. The vignettes cover getting started and
  each app section (Data, Image Processing, Shape Analysis, Statistics and
  Visualization). The README is shorter and links to them. The ad-hoc root
  guides were removed, and their useful content was merged into the vignettes.

* The app has a shared theme (`stk_theme_head()`) with one stylesheet for
  colours, spacing and box styling, plus `stk_box()`, a box wrapper with the
  app's default look.

* A Shape Analysis run now shares its PCA model with the Plotting, Shape
  Reconstruction and PC Contributions tabs for the same session. They load the
  model automatically, so it no longer has to be selected again. File selection
  remains available.

* Image Processing has a new "Split / Cut Images" tab. It exposes
  `split_image()` (vertical or horizontal split, with optional mirroring of
  the parts) and `cut_image_right_half()` (keep the left or right side, with an
  optional offset). Blank suffixes use the automatic `_left`/`_right` names.

* Bug fixes in exported functions:
  - `a2l()` now checks that its input is a 3-dimensional array. Previously the
    check was always true, so 2-dimensional input was not rejected.
  - `pix2chc()` no longer returns a vector for two identical points; it
    returns a 1-row matrix, like other inputs.
  - `tps2coo()` now parses curves from TPS files. Curve lines were removed
    before they were read, so `cur` was always empty. The number of landmarks
    per outline is now read correctly when the file starts with `LM=`.
  - `which_out()` for `Ldk` objects now flags outliers. The standard deviation
    was computed on single values and was `NA`, so nothing was flagged.
  - `as_PCA()` returns an object that is already a `PCA` unchanged. Previously
    it returned `NULL`.
  - `get_chull_volume()` and `get_chull_area()` no longer fail when a group has
    too few points; that group now returns `NULL`.
  - `OutCoe()` no longer requires `norm`; it defaults to `NULL`.
  - `as_df()` on a `PCA` object no longer prints a false "`retain` is too
    ambitious" message when `retain` is omitted.
  - `PCcontrib()` now varies the shapes and labels each facet with the axis
    given in `nax`. Previously every facet showed PC1 variation, labelled
    1, 2, ... instead of the requested axes.
  - `import_Conte()` (used by `import_jpg1()` when you click a point inside the
    shape) now moves up to the top edge before tracing. It used to move down,
    which gave an outline that spilled outside the shape.
  - `img_plot()` and `img_plot0()` no longer fail with "could not find function
    `.title`". They use `graphics::title()` instead.
  - `convert_to_interactive_plot()` now maps the hover text to the plotly
    tooltip. The hover text was stored in the data but never mapped to the
    `text` aesthetic, so the tooltip did not show the specimen ID.

* Removed the exported `plot.PCA()` method. It always failed because it called
  about 20 helper functions that are not defined in the package. Calling
  `plot()` on a `PCA` object now uses R's default method, which does not draw a
  PCA plot. For PCA plots use `boxplot.PCA()`, `PCcontrib()` or the morphospace
  functions.

* Breaking: the Momocs-derived helper functions `coo_*`, `calibrate_*`,
  `PCA2shp_*` and `is_*` are no longer exported and their help pages were
  removed. They remain available internally (for example
  `ShapeToolKit:::coo_area()`). The public API is `shape_analysis()`,
  `shape_plot()`, `cluster_plot()`, `run_shape_app()` and the other
  exports listed in `NAMESPACE`.

* Breaking: about 190 unused functions were removed from the vendored Momocs
  code. They were not reachable from the app or the exported API. This includes
  many internal `coo_*` helpers: trim, scale, flip, slice, resample and jitter
  transformations, and shape descriptors such as circularity, solidity,
  convexity and elongation. The `coo_*` functions still used by the package
  (for example `coo_rotate`, `coo_align`, `coo_interpolate` and
  `coo_baseline`) are retained internally.

* `alphahull` is now a suggested package rather than an import. The default
  2D gap-detection domain (`hull_type`) is now the convex hull, so the default
  analysis works without `alphahull`. Choose `hull_type = "alpha"` (or the
  "Alpha Hull (Concave)" option in the app) to use the alpha hull; it needs
  `install.packages("alphahull")`.

* Added a session-wide start folder in the sidebar. Every file and folder
  chooser in the app opens in this folder first, so users no longer click
  through the folder tree in each module. The start folder is kept while the
  app runs and takes effect after the page is reloaded; the app shows a
  reload prompt when it is set or cleared.

* The app no longer installs missing packages automatically (`shinyFiles`,
  `magick`, `imager`, `colourpicker`, `openxlsx`, `readODS`). When a section
  with missing optional packages is opened, the app asks whether to install
  them from CRAN. Nothing is installed without confirmation.

* Rotation video export now uses optional dependencies (`av`, `webshot2`, and
  `chromote`) instead of requiring them for every installation. Missing packages
  are reported with installation instructions; the plotting module no longer
  installs video dependencies automatically. Removed the unused `nnet` import.

* Automatic EFA harmonic selection now calibrates all specimens using at most
  50 harmonics (or the shortest outline's limit) to reduce calibration time.
  The 99 percent harmonic-power criterion is relative to this ceiling, excluding
  the first harmonic. Explicit harmonic counts are unchanged.

* Fixed Shape Analysis import messages, result metadata, and printed summaries to
  report the actual number of specimens instead of the three outline-container
  components.

* Fixed automatic EFA harmonic calibration to use every specimen rather than
  only the first three. Harmonic selection no longer depends on specimen order,
  and calibration results use the actual specimen names. Automatic counts may
  differ from previous runs; explicitly supplied harmonic counts are unchanged.

* Added an imported-outline overlay to Shape Analysis results, with optional
  common-size scaling and individual shape highlighting to inspect faulty imports.

* Added Clear saved foreground points to Shape Analysis so consecutive runs can
  use different manual selections without restarting the app. Clearing cancels
  pending clicks and clears diagnostic checks while preserving completed results.

* Shape analysis now uses random seed 42 by default for reproducible foreground
  searching, with a selectable seed in the app and the R API. Use `seed = NULL`
  in the API for the previous unseeded behavior. The seed is saved in analysis
  and reconstruction metadata without changing the caller's random state.

* Initial release of ShapeToolKit package
* Added comprehensive shape analysis functions
* Implemented Elliptical Fourier Analysis (EFA) and PCA
* Created visualization tools for hull plots, contour plots, and boxplots
* Added Shiny application for interactive analysis
* Included functions for shape preprocessing and data manipulation