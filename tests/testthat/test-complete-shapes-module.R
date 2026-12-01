make_complete_shapes_image <- function(dir, name = "halved.png") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, name)
  half <- magick::image_composite(
    magick::image_blank(30, 24, "white"),
    magick::image_blank(10, 14, "black"),
    offset = "+8+5", operator = "over"
  )
  magick::image_write(half, path = path)
  path
}

complete_shapes_inputs <- list(
  method = "mirror_right", half_side = "auto", overlap = 5, fill_holes = FALSE,
  blend_seam = FALSE, seam_width = 2, auto_align = FALSE, alignment_method = "edge",
  crop_to_content = TRUE, format = "auto", quality = 90, preserve_transparency = TRUE,
  suffix = "_completed", overwrite = FALSE
)

test_that("complete shapes server does nothing without an input folder", {
  skip_if_not_installed("shinyFiles")
  shiny::testServer(complete_shapes_server, {
    session$setInputs(process = 1)
    expect_null(session$returned())
  })
})

test_that("complete shapes server completes every halved image in the chosen folder", {
  skip_if_not_installed("magick")
  skip_if_not_installed("shinyFiles")
  in_dir <- tempfile("complete_in_")
  out_dir <- tempfile("complete_out_")
  make_complete_shapes_image(in_dir)

  local_mocked_bindings(parseDirPath = function(roots, selection) selection,
                        .package = "shinyFiles")
  shiny::testServer(complete_shapes_server, {
    do.call(session$setInputs, c(
      list(folder_btn = in_dir, outdir_btn = out_dir, process = 1),
      complete_shapes_inputs
    ))
    result <- session$returned()
    expect_equal(result$summary$total_files, 1)
    expect_equal(result$summary$successful_count, 1)
    expect_length(list.files(out_dir), 1)
  })
})
