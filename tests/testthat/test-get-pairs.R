make_paired_pca <- function() {
  x <- list(
    x = matrix(1:16 / 10, ncol = 2),
    fac = data.frame(
      session = factor(rep(c("s1", "s2"), each = 4)),
      type = factor(rep(c("A", "B"), times = 4))
    )
  )
  structure(x, class = "PCA")
}

test_that("get_pairs splits PCA scores by the two levels of fac", {
  pairs <- get_pairs(make_paired_pca(), fac = "session", range = 1:2)
  expect_named(pairs, c("s1", "s2", "fac"))
  expect_equal(dim(pairs$s1), c(4, 2))
  expect_equal(dim(pairs$s2), c(4, 2))
  expect_equal(unique(as.character(pairs$fac$session)), "s1")
})

test_that("get_pairs keeps only the requested PC axes", {
  pairs <- get_pairs(make_paired_pca(), fac = "session", range = 2)
  expect_length(pairs$s1, 4)
  expect_equal(as.numeric(pairs$s2), c(1.3, 1.4, 1.5, 1.6))
})
