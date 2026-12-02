test_that("efourier_i traces a unit circle from a first-harmonic cosine and sine", {
  ef <- list(an = 1, bn = 0, cn = 0, dn = 1)
  coo <- efourier_i(ef, nb.pts = 8)
  expect_equal(dim(coo), c(8, 2))
  expect_equal(colnames(coo), c("x", "y"))
  expect_equal(unname(coo[1, ]), c(1, 0))
  expect_equal(unname(sqrt(coo[, 1]^2 + coo[, 2]^2)), rep(1, 8))
})

test_that("efourier_i shifts the centre by ao and co", {
  ef <- list(an = 1, bn = 0, cn = 0, dn = 1, ao = 2, co = 4)
  coo <- efourier_i(ef, nb.pts = 8)
  expect_equal(mean(coo[, "x"]), 1)
  expect_equal(mean(coo[, "y"]), 2)
})
