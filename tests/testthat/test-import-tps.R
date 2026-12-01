test_that("tps2coo reads landmarks and the SCALE line", {
  tps <- c("LM=3", "0 0", "4 0", "0 3", "SCALE=2")
  res <- tps2coo(tps, curves = FALSE)
  expect_equal(dim(res$coo), c(3, 2))
  expect_equal(unname(res$coo[2, ]), c(4, 0))
  expect_equal(res$scale, 2)
})

test_that("tps2coo returns no curves when none are present", {
  tps <- c("LM=2", "0 0", "1 1", "IMAGE=shape1.jpg")
  res <- tps2coo(tps, curves = TRUE)
  expect_equal(dim(res$coo), c(2, 2))
  expect_null(res$cur)
})

test_that("import_tps names each specimen after its IMAGE line", {
  tps_file <- tempfile(fileext = ".tps")
  on.exit(unlink(tps_file), add = TRUE)
  writeLines(c("LM=3", "0 0", "4 0", "0 3", "IMAGE=shape1.jpg",
               "LM=3", "0 0", "5 0", "0 5", "IMAGE=shape2.jpg"), tps_file)
  res <- import_tps(tps_file, curves = FALSE)
  expect_equal(names(res), c("shape1", "shape2"))
  expect_equal(unname(res$shape2$coo[2, ]), c(5, 0))
})
