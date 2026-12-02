test_that("PCA on an OutCoe returns a PCA with normalised eigenvalues", {
  set.seed(1)
  coe <- matrix(rnorm(40), nrow = 10)
  fac <- data.frame(group = rep(c("a", "b"), 5))
  x <- OutCoe(coe = coe, fac = fac, method = "efourier", norm = TRUE)

  res <- PCA(x)

  expect_s3_class(res, "PCA")
  expect_equal(sum(res$eig), 1)
  expect_equal(res$mshape, colMeans(coe), ignore_attr = TRUE)
  expect_equal(res$fac, fac)
  expect_equal(res$method, "efourier")
  expect_equal(nrow(res$x), 10)
})
