test_that("every exported *_ui builder returns markup namespaced by its id", {
  ui_builders <- c(
    "clustering_ui", "complete_shapes_ui", "data_explorer_ui", "data_import_ui",
    "distribution_ui", "gap_detection_ui", "image_processing_ui", "morph_shapes_ui",
    "morphospace_stability_ui", "overview_ui", "pc_contribution_plots_ui",
    "pca_saturation_ui", "plotting_ui", "shape_analysis_ui", "shape_panel_ui",
    "shape_reconstruction_ui", "split_cut_ui", "start_folder_ui"
  )

  for (fn in ui_builders) {
    ui <- do.call(fn, list(id = "t1"))
    html <- as.character(ui)
    expect_true(grepl('id="t1-', html, fixed = TRUE), info = fn)
  }
})

test_that("run_shape_app stops with the missing package names before launching", {
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) FALSE,
    .package = "base"
  )

  expect_error(run_shape_app(launch.browser = FALSE), "required packages are missing")
})
