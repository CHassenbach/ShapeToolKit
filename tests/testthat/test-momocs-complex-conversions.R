test_that("coo2cpx and cpx2coo convert between coordinates and complex numbers", {
  coo <- cbind(x = c(1, 0, -2), y = c(2, -1, 0.5))
  z <- coo2cpx(coo)
  expect_type(z, "complex")
  expect_equal(Re(z), coo[, "x"])
  expect_equal(Im(z), coo[, "y"])
  expect_equal(cpx2coo(z), coo, ignore_attr = TRUE)
  expect_equal(colnames(cpx2coo(z)), c("x", "y"))
})

test_that("coo2cpx accepts a single point given as a vector", {
  expect_equal(coo2cpx(c(3, 4)), complex(real = 3, imaginary = 4))
})
