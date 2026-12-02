make_symmetric_image <- function(path, width = 40, height = 20) {
  canvas <- magick::image_blank(width, height, color = "white")
  block <- magick::image_blank(width / 4, height / 2, color = "black")
  magick::image_write(magick::image_composite(canvas, block, offset = "+5+5"), path = path)
  path
}

test_that("cut_image_right_half keeps the right half by default", {
  input <- make_symmetric_image(tempfile(fileext = ".png"))
  out_dir <- tempfile("cut_out_")
  res <- cut_image_right_half(input, out_dir, verbose = FALSE)

  expect_s3_class(res, "cut_image_result")
  expect_equal(res$summary$successful_count, 1)
  expect_length(res$failed_files, 0)

  out <- res$processed_files$output_path
  expect_true(file.exists(out))
  expect_match(basename(out), "_right_half\\.png$")
  expect_equal(magick::image_info(magick::image_read(out))$width, 20)
})

test_that("cut_image_right_half with side = 'both' writes left and right halves", {
  input <- make_symmetric_image(tempfile(fileext = ".png"))
  out_dir <- tempfile("cut_out_")
  res <- cut_image_right_half(input, out_dir, crop_options = list(side = "both"), verbose = FALSE)

  expect_equal(res$summary$total_outputs, 2)
  expect_true(all(file.exists(res$processed_files$output_path)))
})

test_that("cut_image_right_half records a file that already exists as failed when overwrite is off", {
  input <- make_symmetric_image(tempfile(fileext = ".png"))
  out_dir <- tempfile("cut_out_")
  cut_image_right_half(input, out_dir, verbose = FALSE)

  res <- cut_image_right_half(input, out_dir, verbose = FALSE)
  expect_equal(res$summary$failed_count, 1)
  expect_equal(res$failed_files, input)
})
