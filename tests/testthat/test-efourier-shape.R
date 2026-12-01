test_that("efourier_shape returns nb.pts points from the given coefficients", {
  shp <- efourier_shape(an = c(1, 0.2), bn = c(0, 0.1), cn = c(0.1, 0),
                        dn = c(0, 1), nb.pts = 40, plot = FALSE)
  expect_equal(dim(shp), c(40, 2))
})

test_that("efourier_shape generates random coefficients when only nb.h is given", {
  set.seed(1)
  shp <- efourier_shape(nb.h = 6, alpha = 2.5, nb.pts = 60, plot = FALSE)
  expect_equal(dim(shp), c(60, 2))
  expect_true(all(is.finite(shp)))
})

test_that("efourier_shape reproduces the circle encoded by its coefficients", {
  shp <- efourier_shape(an = 1, bn = 0, cn = 0, dn = 1, nb.pts = 8,
                        plot = FALSE)
  expect_equal(unname(sqrt(shp[, 1]^2 + shp[, 2]^2)), rep(1, 8))
})
