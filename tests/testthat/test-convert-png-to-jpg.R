make_block_png <- function(path, width = 40, height = 20) {
  canvas <- magick::image_blank(width, height, color = "white")
  block <- magick::image_blank(width / 4, height / 2, color = "black")
  magick::image_write(magick::image_composite(canvas, block, offset = "+5+5"), path = path)
  path
}

test_that("convert_png_to_jpg writes a JPEG named after the input at the requested width", {
  input <- make_block_png(tempfile(fileext = ".png"))
  out_dir <- tempfile("jpg_out_")
  res <- convert_png_to_jpg(input, output_dir = out_dir, dimensions = list(width = 100),
                            padding = 0, crop_to_mask = FALSE, verbose = FALSE)

  expect_true(res$success)
  expect_equal(basename(res$output_file), paste0(tools::file_path_sans_ext(basename(input)), ".jpg"))
  expect_equal(res$processed_size, "100x50")
  out_info <- magick::image_info(magick::image_read(res$output_file))
  expect_equal(out_info$format, "JPEG")
  expect_equal(out_info$width, 100)
})

test_that("convert_png_to_jpg refuses to overwrite an existing output unless asked", {
  input <- make_block_png(tempfile(fileext = ".png"))
  out_dir <- tempfile("jpg_out_")
  args <- list(input, output_dir = out_dir, dimensions = list(width = 50),
               padding = 0, crop_to_mask = FALSE, verbose = FALSE)
  do.call(convert_png_to_jpg, args)

  again <- do.call(convert_png_to_jpg, args)
  expect_false(again$success)
  expect_match(again$message, "overwrite is FALSE")

  forced <- do.call(convert_png_to_jpg, c(args, list(overwrite = TRUE)))
  expect_true(forced$success)
})

test_that("convert_png_to_jpg validates quality before reading any image", {
  input <- make_block_png(tempfile(fileext = ".png"))
  expect_error(convert_png_to_jpg(input, quality = 150),
               "between 0 and 100")
})
