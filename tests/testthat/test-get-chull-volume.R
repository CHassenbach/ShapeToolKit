cube_pca <- function() {
  cube <- as.matrix(expand.grid(c(0, 2), c(0, 2), c(0, 2)))
  structure(list(x = rbind(cube, c(1, 1, 1))), class = "PCA")
}

test_that("get_chull_volume returns the convex hull volume of the first three axes", {
  expect_equal(unname(get_chull_volume(cube_pca())), 8)
})

test_that("get_chull_volume returns one volume per level of fac, NULL for groups with under 4 points", {
  x <- structure(list(x = rbind(
    as.matrix(expand.grid(c(0, 2), c(0, 2), c(0, 2))),
    c(1, 1, 1), c(0, 0, 0), c(4, 0, 0), c(4, 4, 0), c(4, 4, 4)
  )), class = "PCA")
  fac <- factor(c(rep("a", 8), rep("b", 3), rep("c", 2)))
  res <- get_chull_volume(x, fac = fac)
  expect_named(res, c("a", "b", "c"))
  expect_equal(res$a, 8)
  expect_null(res$b)
  expect_null(res$c)
})

test_that("get_chull_volume rejects objects that are not PCA", {
  expect_error(get_chull_volume(list(x = matrix(1:6, 3))),
               "must be a PCA object")
})
