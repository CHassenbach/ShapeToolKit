test_that("OutCoe stores the coefficient matrix, groups and method", {
  coe <- matrix(1:12, nrow = 3)
  fac <- data.frame(group = c("a", "a", "b"))
  x <- OutCoe(coe = coe, fac = fac, method = "efourier", norm = TRUE)

  expect_s3_class(x, "OutCoe")
  expect_s3_class(x, "Coe")
  expect_equal(x$coe, coe)
  expect_equal(x$fac, fac)
  expect_equal(x$method, "efourier")
})

test_that("OutCoe coerces coefficients that are not yet a matrix", {
  x <- OutCoe(coe = as.data.frame(matrix(1:6, nrow = 2)), method = "efourier")
  expect_true(is.matrix(x$coe))
})

test_that("OutCoe requires a method", {
  expect_error(OutCoe(coe = matrix(1:6, nrow = 2)), "a method must be provided")
})
