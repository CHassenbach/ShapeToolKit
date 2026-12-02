test_that("PCA saturation module reports the specimens and PC axes of an uploaded RDS model", {
  set.seed(1)
  pca <- stats::prcomp(matrix(stats::rnorm(40 * 5), nrow = 40, ncol = 5))
  rds_path <- tempfile(fileext = ".rds")
  saveRDS(pca, rds_path)
  on.exit(unlink(rds_path), add = TRUE)

  shiny::testServer(pca_saturation_server, args = list(id = "x"), {
    session$setInputs(pca_file = data.frame(name = "model.rds", size = 1,
                                            type = "application/octet-stream",
                                            datapath = rds_path,
                                            stringsAsFactors = FALSE))
    info <- as.character(output$file_info$html)
    expect_match(info, "Specimens: 40", fixed = TRUE)
    expect_match(info, "PC axes: 5", fixed = TRUE)
  })
})
