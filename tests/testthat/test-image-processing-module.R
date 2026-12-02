make_image_processing_png <- function(dir, name = "shape.png", width = 100, height = 40) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, name)
  # a blank canvas has no content to trim, so draw a block on it
  canvas <- magick::image_blank(width, height, color = "white")
  block <- magick::image_blank(width / 2, height / 2, color = "black")
  magick::image_write(magick::image_composite(canvas, block, offset = "+25+10"), path = path)
  path
}

test_that("convert does nothing and warns when no folder is chosen", {
  skip_if_not_installed("shinyFiles")
  messages <- list()
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(image_processing_server, {
    session$setInputs(convert = 1)
  })

  expect_length(messages, 1)
  expect_equal(messages[[1]]$type, "warning")
  expect_match(messages[[1]]$msg, "choose a folder")
})

test_that("convert resizes every image in the chosen folder and reports success", {
  skip_if_not_installed("magick")
  skip_if_not_installed("shinyFiles")
  in_dir <- tempfile("image_processing_in_")
  out_dir <- tempfile("image_processing_out_")
  make_image_processing_png(in_dir)

  messages <- list()
  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")
  local_mocked_bindings(stk_notify = function(msg, type = "message", ...) {
    messages[[length(messages) + 1]] <<- list(msg = msg, type = type)
  }, .package = "ShapeToolKit")

  shiny::testServer(image_processing_server, {
    session$setInputs(folder_btn = in_dir, outdir_btn = out_dir, format = "png",
                      dim_mode = "width", width = 25, height = 600, padding = 0,
                      quality = 95, background = "white", overwrite = FALSE, convert = 1)
  })

  outputs <- list.files(out_dir, pattern = "\\.png$")
  expect_length(outputs, 1)
  width <- magick::image_info(magick::image_read(file.path(out_dir, outputs)))$width
  expect_equal(width, 25)
  expect_equal(messages[[length(messages)]]$type, "message")
  expect_match(messages[[length(messages)]]$msg, "1/1 successful")
})
