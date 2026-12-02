make_morph_test_png <- function(path) {
  img <- magick::image_blank(width = 80, height = 40, color = "white")
  img <- magick::image_draw(img)
  graphics::rect(10, 10, 30, 30, col = "black", border = NA)
  graphics::rect(50, 5, 70, 35, col = "black", border = NA)
  grDevices::dev.off()
  magick::image_write(img, path, format = "png")
  path
}

test_that("morph shapes module reports the dimensions of an uploaded image", {
  img_path <- make_morph_test_png(tempfile(fileext = ".png"))
  on.exit(unlink(img_path), add = TRUE)

  shiny::testServer(morph_shapes_server, args = list(id = "x"), {
    session$setInputs(upload_image = data.frame(name = "shape.png", size = 1,
                                                type = "image/png", datapath = img_path,
                                                stringsAsFactors = FALSE))
    expect_match(output$image_info, "Dimensions: 80 x 40 pixels", fixed = TRUE)
  })
})

test_that("morph shapes module splits an uploaded image and writes morphed outputs", {
  skip_if_not_installed("imager")
  skip_if_not_installed("magick")
  img_path <- make_morph_test_png(tempfile(fileext = ".png"))
  on.exit(unlink(img_path), add = TRUE)
  work_dir <- tempfile("morph_run_")
  dir.create(work_dir)
  old_wd <- setwd(work_dir)
  on.exit({
    setwd(old_wd)
    unlink(work_dir, recursive = TRUE)
  }, add = TRUE)

  shiny::testServer(morph_shapes_server, args = list(id = "x"), {
    session$setInputs(upload_image = data.frame(name = "shape.png", size = 1,
                                                type = "image/png", datapath = img_path,
                                                stringsAsFactors = FALSE),
                      rotate_image = 0, split_direction = "vertical", split_position = 0.5,
                      mirror_parts = "none", n_steps = 2, threshold = 0.5,
                      output_folder_name = "morph_run", btn_process = 1)
    expect_match(output$process_summary, "Total morphed images", fixed = TRUE)
    out_files <- list.files(file.path(work_dir, "morph_output", "morph_run"))
    expect_gt(length(out_files), 0)
  })
})
