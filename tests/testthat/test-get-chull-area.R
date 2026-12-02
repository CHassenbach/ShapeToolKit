square_pca <- function(pts) {
  structure(list(x = pts), class = "PCA")
}

test_that("get_chull_area returns the convex hull area of the first two axes", {
  pts <- rbind(c(0, 0), c(4, 0), c(4, 3), c(0, 3), c(2, 1))
  x <- square_pca(cbind(pts, 99))
  expect_equal(unname(get_chull_area(x)), 12)
})

test_that("get_chull_area returns one area per level of fac", {
  pts <- rbind(c(0, 0), c(4, 0), c(4, 3), c(0, 3),
               c(10, 0), c(12, 0), c(10, 2))
  x <- square_pca(pts)
  res <- get_chull_area(x, fac = factor(c("a", "a", "a", "a", "b", "b", "b")))
  expect_equal(names(res), c("a", "b"))
  expect_equal(unname(unlist(res)), c(12, 2))
})

test_that("get_chull_area keeps NULL for groups with too few points", {
  pts <- rbind(c(0, 0), c(4, 0), c(4, 3), c(0, 3),
               c(10, 0), c(12, 0))
  x <- square_pca(pts)
  res <- get_chull_area(x, fac = factor(c("a", "a", "a", "a", "b", "b")))
  expect_equal(names(res), c("a", "b"))
  expect_equal(unname(res$a), 12)
  expect_null(res$b)
})

test_that("get_chull_area rejects objects that are not PCA", {
  expect_error(get_chull_area(list(x = matrix(1:6, 3))),
               "must be a PCA object")
})
