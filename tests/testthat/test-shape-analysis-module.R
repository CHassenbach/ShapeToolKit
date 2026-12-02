seeded_analysis_images <- function(path) {
  for (i in seq_len(5L)) {
    pixels <- matrix(1, 80, 100)
    for (column in 8:(22 + i * 2)) {
      height <- 12 + i * 2 + (column %% (i + 2))
      pixels[8:(8 + height), column] <- 0
    }
    jpeg::writeJPEG(pixels, file.path(path, paste0("shape", i, ".jpg")), quality = 1)
  }
}

analysis_inputs <- function(output_file = "module_analysis.xlsx") {
  list(
    output_file = output_file, norm = TRUE, start_point = "left",
    num_pcs = 2, harmonics = NA, threshold = 0.5, seed = 42,
    manual_seed = FALSE
  )
}

test_that("running the analysis writes the workbook and publishes the model folder", {
  skip_if_not_installed("jpeg")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("shinyFiles")
  work <- tempfile("shape_analysis_module_")
  input_path <- file.path(work, "input")
  output_path <- file.path(work, "output")
  dir.create(input_path, recursive = TRUE)
  dir.create(output_path)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  seeded_analysis_images(input_path)

  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")
  store <- shiny::reactiveValues(model_dir = NULL)

  shiny::testServer(shape_analysis_server, args = list(store = store), {
    session$setInputs(shape_dir_btn = input_path, out_dir_btn = output_path)
    do.call(session$setInputs, analysis_inputs())
    session$setInputs(run = 1)
    expect_true(file.exists(file.path(output_path, "module_analysis.xlsx")))
  })

  model_dir <- shiny::isolate(store$model_dir)
  expect_false(is.null(model_dir))
  expect_true(file.exists(file.path(model_dir, "module_analysis_pca_rotation.csv")))
})

test_that("run without an input folder warns and publishes nothing", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  store <- shiny::reactiveValues(model_dir = NULL)

  shiny::testServer(shape_analysis_server, args = list(store = store), {
    do.call(session$setInputs, analysis_inputs())
    session$setInputs(run = 1)
  })

  expect_true(any(vapply(messages, function(m) {
    m$type == "warning" && grepl("choose an input folder", m$msg)
  }, logical(1))))
  expect_null(shiny::isolate(store$model_dir))
})
