stability_test_images <- function(path, n = 5L) {
  for (i in seq_len(n)) {
    pixels <- matrix(1, 80, 100)
    for (column in 8:(22 + i * 2)) {
      height <- 12 + i * 2 + (column %% (i + 2))
      pixels[8:(8 + height), column] <- 0
    }
    jpeg::writeJPEG(pixels, file.path(path, paste0("shape", i, ".jpg")), quality = 1)
  }
}

stability_inputs <- list(
  sampling_mode = "fractions",
  sample_fractions = "0.6,1",
  sample_start_n = 20,
  sample_step_n = 50,
  n_repeats = 2,
  mode = "fast",
  reference_mode = "full_dataset",
  max_pcs = 2,
  grid_resolution = 20,
  norm = TRUE,
  start_point = "left",
  align_orientation = FALSE,
  harmonics = 4,
  seed = 42,
  parallel = FALSE,
  metrics = c("subspace_similarity"),
  x_axis = "fraction",
  show_ci = TRUE
)

test_that("running the analysis on a chosen folder reports completion", {
  skip_if_not_installed("jpeg")
  skip_if_not_installed("shinyFiles")
  input_path <- tempfile("stability_in_")
  dir.create(input_path)
  stability_test_images(input_path)

  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")

  shiny::testServer(morphospace_stability_server, {
    do.call(session$setInputs, c(
      list(shape_dir_btn = input_path, run_analysis = 1),
      stability_inputs
    ))
    expect_match(as.character(output$analysis_status$html), "Analysis complete", fixed = TRUE)
  })

  texts <- vapply(messages, function(m) m$msg, character(1))
  expect_true("Morphospace stability analysis completed." %in% texts)
})

test_that("running without a chosen folder reports an error", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(morphospace_stability_server, {
    session$setInputs(run_analysis = 1)
    expect_match(as.character(output$analysis_status$html), "Ready to run", fixed = TRUE)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "error")
  expect_equal(messages[[1]]$msg, "Please choose a valid input folder.")
})

test_that("step schedule with fewer than three specimens reports an error", {
  skip_if_not_installed("jpeg")
  skip_if_not_installed("shinyFiles")
  input_path <- tempfile("stability_few_")
  dir.create(input_path)
  stability_test_images(input_path, n = 2L)

  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")

  shiny::testServer(morphospace_stability_server, {
    do.call(session$setInputs, c(
      list(shape_dir_btn = input_path, run_analysis = 1),
      utils::modifyList(stability_inputs, list(sampling_mode = "steps"))
    ))
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "error")
  expect_match(messages[[1]]$msg, "Invalid step schedule: Need at least 3 JPG/JPEG files", fixed = TRUE)
})

test_that("non-numeric sample fractions are rejected before analysis", {
  skip_if_not_installed("jpeg")
  skip_if_not_installed("shinyFiles")
  input_path <- tempfile("stability_fr_")
  dir.create(input_path)
  stability_test_images(input_path)

  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")

  shiny::testServer(morphospace_stability_server, {
    do.call(session$setInputs, c(
      list(shape_dir_btn = input_path, run_analysis = 1),
      utils::modifyList(stability_inputs, list(sample_fractions = "abc"))
    ))
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "error")
  expect_equal(messages[[1]]$msg, "Sample fractions must be a comma-separated numeric list.")
})
