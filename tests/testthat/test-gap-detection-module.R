gap_test_scores <- function(n = 40L, n_pcs = 3L) {
  set.seed(7)
  scores <- as.data.frame(matrix(stats::rnorm(n * n_pcs), nrow = n))
  colnames(scores) <- paste0("PC", seq_len(n_pcs))
  scores
}

gap_test_csv <- function(scores, name = "scores.csv") {
  path <- file.path(tempfile("gap_in_"), name)
  dir.create(dirname(path))
  utils::write.csv(scores, path, row.names = FALSE)
  data.frame(name = name, size = file.size(path), type = "text/csv",
             datapath = path, stringsAsFactors = FALSE)
}

test_that("a CSV of PC scores loads and reports its specimen and PC counts", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(gap_detection_server, {
    session$setInputs(pca_data_file = gap_test_csv(gap_test_scores()))
  })

  texts <- vapply(messages, function(m) m$msg, character(1))
  expect_true("Loaded 40 specimens with 3 PCs from file" %in% texts)
})

test_that("a score file with fewer than two PC columns is rejected", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(gap_detection_server, {
    session$setInputs(pca_data_file = gap_test_csv(gap_test_scores(n_pcs = 1L)))
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "error")
  expect_equal(messages[[1]]$msg, "Data must contain at least 2 columns named PC1, PC2, etc.")
})

test_that("an unsupported file type is rejected", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(gap_detection_server, {
    upload <- gap_test_csv(gap_test_scores())
    upload$name <- "scores.txt"
    session$setInputs(pca_data_file = upload)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$msg, "Unsupported file format")
})

test_that("PC scores supplied by Shape Analysis are used without an upload", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")
  scores <- gap_test_scores()

  shiny::testServer(gap_detection_server, args = list(pca_data = shiny::reactive(scores)), {
    session$flushReact()
  })

  expect_length(messages, 1)
  expect_match(messages[[1]]$msg, "Using PCA scores from Shape Analysis: 40 specimens with 3 PCs", fixed = TRUE)
})

test_that("a gap analysis run on loaded scores saves a results file", {
  skip_if_not_installed("shinyFiles")
  out_dir <- tempfile("gap_out_")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(gap_detection_server, {
    session$setInputs(
      pca_data_file = gap_test_csv(gap_test_scores()),
      uncertainty = 10,
      grid_resolution = 50,
      monte_carlo_iterations = 2,
      bootstrap_iterations = 2,
      use_bootstrap_subsample = FALSE,
      manual_pc_pairs = FALSE,
      max_pcs = 3,
      domain_mode = "hull",
      hull_type = "convex",
      hull_buffer = 5,
      uncertainty_type = "gaussian",
      occupancy_method = "radius",
      occupancy_radius = 1.5,
      threshold_1 = 0.95,
      threshold_2 = 0.9,
      threshold_3 = 0.8,
      use_parallel = FALSE,
      output_folder = out_dir,
      run_analysis = 1
    )
    expect_match(output$saved_file_path, "gap_results_.*\\.rds$")
  })

  saved <- list.files(out_dir, pattern = "^gap_results_.*\\.rds$")
  expect_length(saved, 1)
  texts <- vapply(messages, function(m) m$msg, character(1))
  expect_true(any(grepl("^Analysis complete! Detected", texts)))
})

test_that("a run with grid resolution outside 50-500 is refused", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(gap_detection_server, args = list(pca_data = shiny::reactive(gap_test_scores())), {
    session$setInputs(uncertainty = 10, grid_resolution = 20, run_analysis = 1)
  })

  expect_length(messages, 2)
  expect_equal(messages[[2]]$type, "error")
  expect_equal(messages[[2]]$msg, "Grid resolution must be between 50 and 500")
})
