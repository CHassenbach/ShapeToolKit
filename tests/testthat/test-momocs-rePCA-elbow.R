test_that("rePCA projects new coefficients onto the existing rotation after centring", {
  rot <- matrix(c(1, 0, 0, 1, 1, 1), nrow = 3, ncol = 2,
                dimnames = list(c("a1", "a2", "a3"), c("PC1", "PC2")))
  coe <- matrix(c(1, 2, 3, 4, 5, 7), nrow = 2, ncol = 3,
                dimnames = list(c("s1", "s2"), c("a1", "a2", "a3")))
  pca <- structure(list(method = "efourier", x = NULL, rotation = rot), class = "PCA")
  Coe <- list(method = "efourier", coe = coe, fac = factor(c("g1", "g2")))

  res <- rePCA(pca, Coe)
  centred <- sweep(coe, 2, colMeans(coe))
  expect_equal(unname(res$x), unname(centred %*% rot))
  expect_equal(rownames(res$x), c("s1", "s2"))
  expect_equal(res$fac, Coe$fac)
})

test_that("rePCA warns when the coefficient method differs from the PCA", {
  rot <- matrix(1, nrow = 2, ncol = 1, dimnames = list(c("a1", "a2"), "PC1"))
  coe <- matrix(c(1, 2, 3, 4), nrow = 2, dimnames = list(c("s1", "s2"), c("a1", "a2")))
  pca <- structure(list(method = "efourier", x = NULL, rotation = rot), class = "PCA")
  Coe <- list(method = "rfourier", coe = coe, fac = factor(c("g1", "g2")))
  expect_warning(rePCA(pca, Coe), "methods differ")
})

test_that("rePCA is only defined for PCA objects", {
  expect_error(rePCA(structure(list(), class = "other"), list()), "method only defined for PCA")
})

test_that("elbow_plot returns a result with WCSS for each candidate k", {
  set.seed(42)
  data <- data.frame(
    x = c(rnorm(20, 0), rnorm(20, 5), rnorm(20, 10)),
    y = c(rnorm(20, 0), rnorm(20, 5), rnorm(20, 0))
  )
  res <- elbow_plot(data, "x", "y",
                    clustering_options = list(min_k = 1, max_k = 4, nstart = 5),
                    verbose = FALSE)
  expect_s3_class(res, "elbow_plot_result")
  expect_equal(res$wcss_data$k, 1:4)
  expect_true(all(diff(res$wcss_data$wcss) <= 0))
  expect_true(inherits(res$plot, "ggplot"))
})
