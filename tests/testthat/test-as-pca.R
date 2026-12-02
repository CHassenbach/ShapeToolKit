test_that("as_PCA adds the PCA class and the fac table to a plain list", {
  x <- list(x = matrix(1:4, 2), rotation = diag(2))
  res <- as_PCA(x, fac = data.frame(g = c("a", "b")))
  expect_s3_class(res, "PCA")
  expect_equal(res$fac$g, c("a", "b"))
})

test_that("as_PCA returns an existing PCA object unchanged", {
  pca <- structure(list(x = matrix(1:4, 2), rotation = diag(2)), class = "PCA")
  expect_equal(as_PCA(pca), pca)
})
