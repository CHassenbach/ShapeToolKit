test_that("extract_pca_model returns the components needed for reconstruction", {
  pca <- structure(
    list(rotation = matrix(1, 2, 2), center = c(a = 0, b = 0),
         sdev = c(2, 1), method = "efourier", extra = "ignored"),
    class = "PCA"
  )
  model <- extract_pca_model(pca)
  expect_named(model, c("rotation", "center", "sdev", "method"))
  expect_equal(model$sdev, c(2, 1))
  expect_equal(model$method, "efourier")
})

test_that("extract_pca_model rejects objects that are not PCA results", {
  expect_error(extract_pca_model(list(sdev = 1)), "PCA object")
})

test_that("extract_pca_model rejects a PCA object missing an essential component", {
  pca <- structure(list(rotation = matrix(1), center = 0, sdev = NULL), class = "PCA")
  expect_error(extract_pca_model(pca), "missing essential components")
})

test_that("scree_plot defaults to the axes needed to reach 99% of variance", {
  pca <- structure(list(sdev = sqrt(c(10, 1, 0.1))), class = "PCA")
  p <- scree_plot(pca)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), scree_min(pca, 0.99))
})

test_that("scree_plot shows only the requested axes", {
  pca <- structure(list(sdev = sqrt(c(10, 1, 0.1))), class = "PCA")
  p <- scree_plot(pca, nax = 1:2)
  expect_equal(nrow(p$data), 2)
  expect_equal(as.character(p$data$axis), c("1", "2"))
})
