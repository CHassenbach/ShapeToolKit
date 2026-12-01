test_that("reconstruction module loads the model published to the store", {
  loaded_from <- character()
  testthat::local_mocked_bindings(
    load_reconstruction_csv = function(folder_path, ...) {
      loaded_from <<- c(loaded_from, folder_path)
      list(rotation = matrix(0, 2, 2), center = c(a = 0, b = 0), sdev = c(1, 1),
           parameters = list(n_components = 2))
    },
    .package = "ShapeToolKit"
  )
  store <- shiny::reactiveValues(model_dir = NULL)
  shiny::testServer(shape_reconstruction_server, args = list(store = store), {
    store$model_dir <- "C:/models/run1"
    session$flushReact()
    expect_equal(loaded_from, "C:/models/run1")
  })
})

test_that("plotting module loads the PCA model published to the store", {
  loaded_from <- character()
  testthat::local_mocked_bindings(
    load_pca_model_for_plotting = function(data_file_path) {
      loaded_from <<- c(loaded_from, data_file_path)
      list(rotation = matrix(0, 2, 2), center = c(a = 0, b = 0), sdev = c(1, 1),
           method = "efourier", n_harmonics = 1)
    },
    .package = "ShapeToolKit"
  )
  store <- shiny::reactiveValues(model_dir = NULL)
  shiny::testServer(plotting_server,
                    args = list(data_reactive = shiny::reactive(NULL), store = store), {
    store$model_dir <- "C:/models/run1"
    session$flushReact()
    expect_equal(loaded_from, "C:/models/run1")
  })
})

test_that("modules without a store do not attempt to load a published model", {
  loaded_from <- character()
  testthat::local_mocked_bindings(
    load_reconstruction_csv = function(folder_path, ...) {
      loaded_from <<- c(loaded_from, folder_path)
      NULL
    },
    .package = "ShapeToolKit"
  )
  shiny::testServer(shape_reconstruction_server, {
    session$flushReact()
    expect_length(loaded_from, 0)
  })
})
