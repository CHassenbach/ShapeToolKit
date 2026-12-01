mk_shape <- function(sx, sy) {
  t <- seq(0, 2 * pi, length.out = 60)[-60]
  cbind((1 + sx) * cos(t), (1 + sy) * sin(t))
}

make_efourier <- function() {
  out <- Out(list(mk_shape(0, 0), mk_shape(0.2, -0.1), mk_shape(-0.1, 0.3)))
  efourier(out, nb.h = 4)
}

test_that("rm_asym zeroes only the B and C coefficient blocks", {
  ef <- make_efourier()
  nb.h <- ncol(ef$coe) / 4
  res <- rm_asym(ef)
  expect_true(all(res$coe[, (nb.h + 1):(nb.h * 3)] == 0))
  keep <- c(1:nb.h, (nb.h * 3 + 1):(nb.h * 4))
  expect_equal(res$coe[, keep], ef$coe[, keep])
})

test_that("rm_sym zeroes only the A and D coefficient blocks", {
  ef <- make_efourier()
  nb.h <- ncol(ef$coe) / 4
  res <- rm_sym(ef)
  expect_true(all(res$coe[, c(1:nb.h, (nb.h * 3 + 1):(nb.h * 4))] == 0))
  keep <- (nb.h + 1):(nb.h * 3)
  expect_equal(res$coe[, keep], ef$coe[, keep])
})

test_that("rm_sym and rm_asym reject non-efourier outlines", {
  ef <- make_efourier()
  ef$method <- "tfourier"
  expect_error(rm_asym(ef), "efourier")
  expect_error(rm_sym(ef), "efourier")
})

test_that("rm_sym rejects objects that are not OutCoe", {
  expect_error(rm_sym(list(coe = 1)), "OutCoe")
})
