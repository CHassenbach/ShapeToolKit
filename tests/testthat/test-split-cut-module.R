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
