test_that("symmetry returns AD, BC, amp and sym per specimen", {
  t <- seq(0, 2 * pi, length.out = 120)
  mk <- function(sx, sy) cbind((1 + sx) * cos(t), (1 + sy) * sin(t))
  out <- Out(list(mk(0, 0), mk(0.08, -0.04), mk(-0.06, 0.05)))
  ef <- suppressMessages(efourier(out, 12))

  res <- symmetry(ef)
  expect_equal(dim(res), c(3, 4))
  expect_equal(colnames(res), c("AD", "BC", "amp", "sym"))
  # Shapes symmetric about both axes have no B/C (asymmetric) energy
  expect_equal(unname(res[, "sym"]), rep(1, 3), tolerance = 1e-6)
  expect_equal(unname(res[, "BC"]), rep(0, 3), tolerance = 1e-6)
})

test_that("symmetry is below 1 for a shape asymmetric about the x-axis", {
  t <- seq(0, 2 * pi, length.out = 120)
  asym <- cbind(cos(t), sin(t) + 0.3 * cos(t))
  out <- Out(list(asym, cbind(cos(t), sin(t))))
  ef <- suppressMessages(efourier(out, 12))

  res <- symmetry(ef)
  expect_lt(res[1, "sym"], 1)
  expect_equal(unname(res[2, "sym"]), 1, tolerance = 1e-6)
})

test_that("symmetry refuses OutCoe objects not built with efourier", {
  t <- seq(0, 2 * pi, length.out = 60)
  out <- Out(list(cbind(cos(t), sin(t))))
  ef <- suppressMessages(efourier(out, 4))
  ef$method <- "tfourier"
  expect_error(symmetry(ef), "efourier")
})
