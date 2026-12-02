test_that("m2d converts a shape matrix into a data.frame with x and y columns", {
  m <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2)
  expect_equal(m2d(m), data.frame(x = c(1, 2, 3), y = c(4, 5, 6)))
})

test_that("m2d rejects matrices that are not two-column shapes", {
  expect_error(m2d(matrix(1:6, ncol = 3)), "must be a shp")
})

test_that("a2l splits a 3-dimensional array into one matrix per slice", {
  a <- array(1:12, dim = c(3, 2, 2))
  l <- a2l(a)
  expect_length(l, 2)
  expect_equal(l[[1]], a[, , 1])
  expect_equal(l[[2]], a[, , 2])
})

test_that("a2l rejects inputs that are not 3-dimensional arrays", {
  expect_error(a2l(1:6), "An array of dimension 3")
  expect_error(a2l(matrix(1:6, ncol = 2)), "An array of dimension 3")
})
