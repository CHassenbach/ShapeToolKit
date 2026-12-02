test_that("PCcontrib varies shapes along the requested axes", {
  set.seed(1)
  coe <- matrix(rnorm(30 * 12, sd = c(rep(1, 12), rep(0.2, 12))), 30)
  x <- PCA(OutCoe(coe = coe, fac = data.frame(g = rep(c("a", "b"), 15)),
                  method = "efourier", norm = TRUE))
  pdf(NULL)
  on.exit(dev.off())

  both <- PCcontrib(x, nax = 2:3)$gg$data
  expect_equal(sort(unique(both$nax)), c(2, 3))

  only2 <- PCcontrib(x, nax = 2)$gg$data
  expect_equal(both$x_c[both$nax == 2], only2$x_c, tolerance = 1e-8)

  only1 <- PCcontrib(x, nax = 1)$gg$data
  expect_false(isTRUE(all.equal(range(only2$x_c), range(only1$x_c))))
})
