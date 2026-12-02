make_convert_image_file <- function(path, width = 40, height = 20) {
  canvas <- magick::image_blank(width, height, color = "white")
  block <- magick::image_blank(width / 4, height / 2, color = "black")
  magick::image_write(magick::image_composite(canvas, block, offset = "+5+5"), path = path)
  path
}

test_that("convert_png_to_image converts every image in a folder to the requested format", {
  skip_if_not_installed("magick")
  in_dir <- tempfile("convert_in_")
  dir.create(in_dir)
  make_convert_image_file(file.path(in_dir, "a.png"))
  make_convert_image_file(file.path(in_dir, "b.png"))
  out_dir <- tempfile("convert_out_")

  res <- convert_png_to_image(in_dir, output_dir = out_dir, dimensions = list(width = 50),
                              padding = 0, crop_to_mask = FALSE, format = "bmp",
                              verbose = FALSE)

  expect_equal(nrow(res), 2)
  expect_true(all(res$success))
  expect_setequal(basename(res$output_file), c("a.bmp", "b.bmp"))
  expect_equal(magick::image_info(magick::image_read(res$output_file[1]))$format, "BMP")
})

test_that("convert_png_to_image rejects an unsupported output format", {
  skip_if_not_installed("magick")
  input <- make_convert_image_file(tempfile(fileext = ".png"))
  expect_error(convert_png_to_image(input, format = "gif", verbose = FALSE),
               "must be one of")
})
