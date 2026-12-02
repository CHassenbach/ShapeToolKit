test_that("scree_min returns the smallest number of axes reaching the cumulative proportion", {
  pca <- structure(list(sdev = sqrt(c(8, 1, 1))), class = "PCA")
  expect_equal(scree_min(pca, 0.5), 1)
  expect_equal(scree_min(pca, 0.85), 2)
  expect_equal(scree_min(pca, 1.5), 3)
})

test_that("scree_min returns all axes when no proportion is given", {
  pca <- structure(list(sdev = sqrt(c(8, 1, 1))), class = "PCA")
  expect_output(n <- scree_min(pca), "All axes returned")
  expect_equal(n, 3)
})

test_that("compute_pca_saturation keeps only sample sizes at or above the minimum", {
  set.seed(1)
  scores <- matrix(rnorm(40 * 3), nrow = 40, ncol = 3)
  res <- compute_pca_saturation(scores, bootstrap_iterations = 5, seed = 1)
  expect_s3_class(res, "pca_saturation")
  expect_equal(res$parameters$sample_sizes, seq(8, 40, by = 4))
  expect_equal(res$parameters$n_pcs_analyzed, 3)
})

test_that("compute_pca_saturation limits the analysis to the requested number of PCs", {
  scores <- matrix(rnorm(40 * 3), nrow = 40, ncol = 3)
  res <- compute_pca_saturation(scores, pcs_to_analyze = 2, bootstrap_iterations = 5, seed = 1)
  expect_equal(res$parameters$n_pcs_analyzed, 2)
})

test_that("compute_pca_saturation is reproducible for a fixed seed", {
  scores <- matrix(rnorm(40 * 3), nrow = 40, ncol = 3)
  a <- compute_pca_saturation(scores, bootstrap_iterations = 5, seed = 7)
  b <- compute_pca_saturation(scores, bootstrap_iterations = 5, seed = 7)
  expect_equal(a$saturation_data, b$saturation_data)
})

test_that("compute_pca_saturation drops rows with missing scores and warns", {
  scores <- matrix(rnorm(40 * 3), nrow = 40, ncol = 3)
  scores[1, 2] <- NA
  expect_warning(
    res <- compute_pca_saturation(scores, bootstrap_iterations = 5, seed = 1),
    "NA values"
  )
  expect_equal(res$parameters$n_specimens, 39)
})

test_that("compute_pca_saturation rejects non-numeric input", {
  expect_error(
    compute_pca_saturation(data.frame(a = letters[1:10])),
    "must be numeric"
  )
})

test_that("compute_pca_saturation errors when no sample size is large enough", {
  scores <- matrix(rnorm(20 * 2), nrow = 20, ncol = 2)
  expect_error(
    compute_pca_saturation(scores, sample_sizes = c(2, 3), min_sample_size = 5),
    "No valid sample sizes"
  )
})
