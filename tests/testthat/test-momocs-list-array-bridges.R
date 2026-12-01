test_that("l2m and m2l convert between a coordinate list and a matrix", {
  l <- list(x = 1:3, y = c(4, 5, 6))
  m <- l2m(l)
  expect_equal(colnames(m), c("x", "y"))
  expect_equal(m[, "y"], c(4, 5, 6), ignore_attr = TRUE)
  expect_equal(m2l(m), list(x = c(1, 2, 3), y = c(4, 5, 6)))
})

test_that("d2m converts a two-column data frame and rejects other shapes", {
  m <- d2m(data.frame(a = 1:2, b = 3:4))
  expect_equal(colnames(m), c("x", "y"))
  expect_equal(unname(m[, "y"]), c(3, 4))
  expect_error(d2m(data.frame(a = 1, b = 2, c = 3)), "two columns")
})

test_that("l2a stacks a named list of shapes into a 3-D array", {
  shapes <- list(A = cbind(1:2, 3:4), B = cbind(5:6, 7:8))
  a <- l2a(shapes)
  expect_equal(dim(a), c(2, 2, 2))
  expect_equal(dimnames(a)[[3]], c("A", "B"))
  expect_equal(a[, "y", "B"], c(7, 8), ignore_attr = TRUE)
})

test_that("l2a rejects shapes with different numbers of points", {
  expect_error(l2a(list(cbind(1:2, 3:4), cbind(1:3, 4:6))), "same dimensions")
})

test_that("a2m and m2a are inverse operations on a shape array", {
  a <- l2a(list(A = cbind(1:2, 3:4), B = cbind(5:6, 7:8)))
  m <- a2m(a)
  expect_equal(dim(m), c(2, 4))
  expect_equal(colnames(m), c("x1", "x2", "y1", "y2"))
  expect_equal(rownames(m), c("A", "B"))
  expect_equal(unname(m["A", ]), c(1, 2, 3, 4))
  expect_equal(m2a(m), a)
})

test_that("m2ll slices a matrix into one block per shape", {
  m <- cbind(x = 1:5, y = 11:15)
  blocks <- m2ll(m, index = c(2, 3))
  expect_length(blocks, 2)
  expect_equal(blocks[[1]], m[1:2, ])
  expect_equal(blocks[[2]], m[3:5, ])
  expect_identical(m2ll(m), m)
  expect_error(m2ll(m, index = c(2, 2)), "must match")
})
