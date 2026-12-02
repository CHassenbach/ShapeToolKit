seeded_reconstruction_images <- function(path) {
  for (i in seq_len(5L)) {
    pixels <- matrix(1, 80, 100)
    for (column in 8:(22 + i * 2)) {
      height <- 12 + i * 2 + (column %% (i + 2))
      pixels[8:(8 + height), column] <- 0
    }
    jpeg::writeJPEG(pixels, file.path(path, paste0("shape", i, ".jpg")), quality = 1)
  }
}

test_that("reconstruction from a model published to the store returns a shape", {
  skip_if_not_installed("jpeg")
  skip_if_not_installed("shinyFiles")
  work <- tempfile("shape_reconstruction_")
  input_path <- file.path(work, "input")
  dir.create(input_path, recursive = TRUE)
  seeded_reconstruction_images(input_path)
  analysis <- shape_analysis(input_path, output_dir = work, output_file = "analysis.xlsx",
                             num_pcs = 2, harmonics = 4, verbose = FALSE)
  model_dir <- dirname(analysis$reconstruction_files$rotation)

  store <- shiny::reactiveValues(model_dir = NULL)
  shiny::testServer(shape_reconstruction_server, args = list(store = store), {
    store$model_dir <- model_dir
    session$setInputs(score_type = "sd", pc1 = 1, pc2 = 0, reconstruct = 1)
    info <- output$reconstruction_info
    expect_match(info, "Reconstruction successful", fixed = TRUE)
    expect_match(info, "PC1 = 1", fixed = TRUE)
    expect_match(info, "Number of outline points: ", fixed = TRUE)
  })
})

test_that("reconstruct without a loaded model warns and shows no shape", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(shape_reconstruction_server, {
    session$setInputs(score_type = "sd", reconstruct = 1)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "warning")
  expect_match(messages[[1]]$msg, "load a reconstruction model")
})
