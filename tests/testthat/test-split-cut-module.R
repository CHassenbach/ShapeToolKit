make_split_cut_image <- function(dir, name = "shape.png", width = 100, height = 40) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, name)
  magick::image_write(magick::image_blank(width, height, color = "white"), path = path)
  path
}

test_that("split mode writes one file per part with default suffixes", {
  skip_if_not_installed("magick")
  in_dir <- tempfile("split_cut_in_")
  out_dir <- tempfile("split_cut_out_")
  input <- make_split_cut_image(in_dir)

  result <- split_cut_run(input, out_dir, operation = "split", split_position = 0.5)

  expect_s3_class(result, "split_image_result")
  outputs <- sort(basename(result$processed_files$output_path))
  expect_equal(outputs, c("shape_left.png", "shape_right.png"))
  widths <- vapply(outputs, function(f) magick::image_info(magick::image_read(file.path(out_dir, f)))$width, numeric(1))
  expect_equal(unname(widths), c(50, 50))
})

test_that("split mode uses a custom suffix for the first part only", {
  skip_if_not_installed("magick")
  in_dir <- tempfile("split_cut_in_")
  out_dir <- tempfile("split_cut_out_")
  input <- make_split_cut_image(in_dir)

  result <- split_cut_run(input, out_dir, operation = "split", suffix_first = "_a", suffix_second = "")

  outputs <- sort(basename(result$processed_files$output_path))
  expect_equal(outputs, c("shape_a.png", "shape_right.png"))
})

test_that("split/cut server does nothing without an input folder", {
  skip_if_not_installed("shinyFiles")
  shiny::testServer(split_cut_server, {
    session$setInputs(run = 1, mode = "split")
    expect_null(session$returned())
  })
})

test_that("split/cut server splits every image in the chosen folder", {
  skip_if_not_installed("magick")
  skip_if_not_installed("shinyFiles")
  in_dir <- tempfile("split_cut_in_")
  out_dir <- tempfile("split_cut_out_")
  make_split_cut_image(in_dir)

  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")
  shiny::testServer(split_cut_server, {
    session$setInputs(folder_btn = in_dir, outdir_btn = out_dir, mode = "split",
                      direction = "vertical", split_position = 0.5, mirror_parts = "none",
                      suffix_first = "", suffix_second = "", format = "auto",
                      quality = 90, overwrite = FALSE, run = 1)
    result <- session$returned()
    expect_s3_class(result, "split_image_result")
    expect_equal(sort(basename(result$processed_files$output_path)),
                 c("shape_left.png", "shape_right.png"))
  })
})

test_that("split/cut server runs cut mode when selected", {
  skip_if_not_installed("magick")
  skip_if_not_installed("shinyFiles")
  in_dir <- tempfile("split_cut_in_")
  out_dir <- tempfile("split_cut_out_")
  make_split_cut_image(in_dir)

  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")
  shiny::testServer(split_cut_server, {
    session$setInputs(folder_btn = in_dir, outdir_btn = out_dir, mode = "cut",
                      side = "left", offset_percent = 0, format = "auto",
                      quality = 90, overwrite = FALSE, run = 1)
    result <- session$returned()
    expect_s3_class(result, "cut_image_result")
    expect_equal(basename(result$processed_files$output_path), "shape_left_half.png")
  })
})

test_that("cut mode keeps only the right half", {
  skip_if_not_installed("magick")
  in_dir <- tempfile("split_cut_in_")
  out_dir <- tempfile("split_cut_out_")
  input <- make_split_cut_image(in_dir)

  result <- split_cut_run(input, out_dir, operation = "cut", side = "right", offset_percent = 0)

  expect_s3_class(result, "cut_image_result")
  expect_equal(basename(result$processed_files$output_path), "shape_right_half.png")
  expect_equal(result$summary$successful_count, 1)
  width <- magick::image_info(magick::image_read(result$processed_files$output_path))$width
  expect_equal(width, 50)
})
