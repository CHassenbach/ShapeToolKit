make_split_image_file <- function(dir, name = "wide.png", width = 100, height = 40) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, name)
  magick::image_write(magick::image_blank(width, height, color = "white"), path = path)
  path
}

test_that("split_image writes one file per part and reports success", {
  skip_if_not_installed("magick")
  input <- make_split_image_file(tempfile("split_in_"))
  out_dir <- tempfile("split_out_")

  result <- split_image(input, out_dir,
                        split_options = list(direction = "vertical", split_position = 0.5),
                        verbose = FALSE)

  expect_s3_class(result, "split_image_result")
  expect_equal(result$summary$successful_count, 1)
  expect_equal(result$summary$total_outputs, 2)
  expect_length(result$failed_files, 0)
  expect_setequal(basename(result$processed_files$output_path),
                  c("wide_left.png", "wide_right.png"))
  expect_true(all(file.exists(result$processed_files$output_path)))
})

test_that("split_image rejects input files that do not exist", {
  skip_if_not_installed("magick")
  expect_error(split_image(file.path(tempdir(), "missing_image.png"), tempfile()),
               "do not exist")
})
