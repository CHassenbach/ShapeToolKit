test_that("PC contributions module shows the model published to the store", {
  testthat::local_mocked_bindings(
    load_reconstruction_csv = function(folder_path, ...) {
      list(rotation = matrix(0, 4, 3), center = c(a = 0, b = 0, c = 0, d = 0),
           sdev = c(2, 1, 0.5), variance_explained = c(60, 30, 10),
           parameters = list(n_components = 3, n_harmonics = 2))
    },
    .package = "ShapeToolKit"
  )
  store <- shiny::reactiveValues(model_dir = NULL)
  shiny::testServer(pc_contribution_plots_server, args = list(store = store), {
    store$model_dir <- "C:/models/run1"
    session$flushReact()
    expect_match(output$model_info_ui$html, "Coefficients", fixed = TRUE)
    expect_match(output$pc_select_ui$html, "PC3 (10.00%)", fixed = TRUE)
  })
})
