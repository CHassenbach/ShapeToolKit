make_scores_pca <- function() {
  structure(list(
    x = matrix(1:6, ncol = 2),
    fac = data.frame(g = factor(c("a", "a", "b")))
  ), class = "PCA")
}

test_that("as_df.PCA returns the grouping column and all axes by default, silently", {
  expect_silent(df <- as_df(make_scores_pca()))
  expect_named(df, c("g", "V1", "V2"))
  expect_equal(nrow(df), 3)
})

test_that("as_df.PCA keeps only the first `retain` axes", {
  df <- as_df(make_scores_pca(), retain = 1)
  expect_named(df, c("g", "V1"))
})

test_that("as_df.Coe without fac returns the coefficient matrix as a data frame", {
  df <- as_df(structure(list(coe = matrix(1:4, 2)), class = "Coe"))
  expect_s3_class(df, "data.frame")
  expect_equal(unname(as.matrix(df)), matrix(1:4, 2), ignore_attr = TRUE)
})
